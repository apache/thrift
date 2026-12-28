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

/**
    JSON protocol implementation for thrift.
    This is a full-feature protocol supporting Write and Read.
    Please see the C++ class header for a detailed description of the protocol's wire format
    Adapted from netstd C# version
 */
public class TJSONProtocol: TProtocol, TKeyReadingProtocol {
    static let Version: Int = 1

    public var transport: TTransport {
        didSet {
            lender = transport as? TLendingTransport
        }
    }
    /// The transport, if it can lend what it has in memory
    private var lender: TLendingTransport?
    public var recursionDepth: Int = 0 {
        didSet {
            if oldValue == 0 {
                isStructComplete = false
            } else if recursionDepth == 0 && !isStructComplete {
                // An error has ended the outermost struct, and with it what was around it. The
                // next struct does not belong to that.
                resetContext()
            }
        }
    }
    /// Whether the outermost struct has come to its end
    private var isStructComplete = true

    private var budget = TMessageBudget()
    let keyReading: TKeyReading? = TKeyReading()
    private var contextStack: JSONContextStack = JSONContextStack()
    private var currentContext: JSONBaseContext?
    private var context: JSONBaseContext {
        get throws {
            if (currentContext != nil) {
                return currentContext!
            }
            throw TProtocolError(error: .depthLimit, message: "Current context is nil")
        }
    }

    /**
     Reader that manages a 1-byte buffer
     */
    private var optionalReader: LookaheadReader?
    private var reader: LookaheadReader {
        get throws {
            if (optionalReader != nil) {
                return optionalReader!
            }
            throw TProtocolError(error: .depthLimit, message: "Lookahead reader is nil")
        }
    }

    // MARK: TJSONProtocol Constructor
    public required init(on transport: TTransport) {
        self.transport = transport
        lender = transport as? TLendingTransport
        currentContext = JSONBaseContext(on: self)
        optionalReader = LookaheadReader(on: self)
    }

    // MARK: TJSONProtocol helpers
    /**
     Push a new JSON context onto the context stack
     */
    func pushContext(_ context: JSONBaseContext) {
        contextStack.push(context)
        currentContext = context
    }

    /**
     Pop current JSON context from the context stack
     */
    func popContext() {
        guard !contextStack.isEmpty() else { return }
        _ = contextStack.pop()
        currentContext = contextStack.isEmpty() ? JSONBaseContext(on: self) : contextStack.peek()
    }

    /**
     Reset context stack to pristine state. Allows for reusal of the protocol even in cases where the protocol instance
     was in an undefined state due to dangling/stale/obsolete contexts
     */
    func resetContext() {
        if (!contextStack.isEmpty()) {
            // An error has ended the last message: a byte that was read ahead belongs to that one.
            optionalReader = LookaheadReader(on: self)
        }
        contextStack.clear()
        currentContext = JSONBaseContext(on: self)
    }

    /**
     Read a byte that must match bytes[0]; otherwise an exception is thrown.
     - bytes: Input bytes array
     */
    func readJsonSyntaxChar(bytes: [UInt8]) throws {
        let ch: UInt8 = try reader.read()
        if (ch != bytes[0]) {
            throw TProtocolError(error: .invalidData, message: "Unexpected character: \(ch.asCharacter())")
        }
    }

    /**
     Write the bytes in array buffer as a JSON characters, escaping as needed
     */
    func writeJsonString(bytes: [UInt8]) throws {
        try context.writeConditionalDelimiter()

        let backslash = TJSONProtocolConstants.Backslash[0]
        let table = TJSONProtocolConstants.JsonCharTable
        var json = TJSONProtocolConstants.Quote
        json.reserveCapacity(bytes.count + 2)
        for byte in bytes {
            // 1 for a character that stands for itself, 0 for one without a short escape
            let isInTable = Int(byte) < table.count
            let escape = isInTable ? table[Int(byte)] : byte == backslash ? backslash : 1
            if (escape == 1) {
                json.append(byte)
            } else if (escape > 1) {
                json += [backslash, escape]
            } else {
                json += TJSONProtocolConstants.EscSequences
                json += [(byte >> 4).toHexChar(), byte.toHexChar()]
            }
        }
        json += TJSONProtocolConstants.Quote
        try transport.write(data: Data(json))
    }

    /**
     Write out number as a JSON value. If the context dictates so, it will be wrapped in quotes to
     output as a JSON string.
     */
    func writeJsonInteger(num: Int64) throws {
        try context.writeConditionalDelimiter()
        let str: String = String(num)

        let escapeNum: Bool = try context.escapeNumbers()
        if (escapeNum) {
            try transport.write(data: Data(bytes: TJSONProtocolConstants.Quote, count: TJSONProtocolConstants.Quote.count))
        }

        let strData: Data = str.data(using: .utf8)!
        try transport.write(data: strData)

        if (escapeNum) {
            try transport.write(data: Data(bytes: TJSONProtocolConstants.Quote, count: TJSONProtocolConstants.Quote.count))
        }
    }

    /**
     Write out a double as a JSON value. If it is Nan or Infinity or if the context dictates escaping, write out as JSON string.
     */
    func writeJsonDouble(num: Double) throws {
        try context.writeConditionalDelimiter()
        // Swift's own strings for NaN and Infinity are not the ones that the protocol defines.
        let special = !num.isFinite
        let str = num.isNaN ? "NaN"
                            : num.isInfinite ? (num < 0 ? "-Infinity" : "Infinity") : String(num)

        let escapeNum = try context.escapeNumbers()
        let escapeNumOrSpecial = special || escapeNum
        if (escapeNumOrSpecial) {
            try transport.writeJSONQuote()
        }

        if let strData = str.data(using: .utf8) {
            try transport.write(data: strData)
        } else {
            throw TProtocolError(error: .invalidData, message: "Cannot convert double number to data bytes")
        }

        if (escapeNumOrSpecial) {
            try transport.writeJSONQuote()
        }
    }

    /**
     Write out contents of byte array as a JSON string with base-64 encoded data
     */
    func writeJsonBase64(bytes: [UInt8]) throws {
        try context.writeConditionalDelimiter()

        var json = Data(TJSONProtocolConstants.Quote)
        json.append(Data(bytes).base64EncodedData())
        // The protocol leaves out the fill bytes.
        json.removeLast((3 - bytes.count % 3) % 3)
        json.append(contentsOf: TJSONProtocolConstants.Quote)
        try transport.write(data: json)
    }

    func writeJsonObjectStart() throws {
        try context.writeConditionalDelimiter()
        try transport.writeJSONLeftBrace()
        pushContext(JSONPairContext(on: self))
    }

    func writeJsonObjectEnd() throws {
        popContext()
        try transport.writeJSONRightBrace()
    }

    func writeJsonArrayStart() throws {
        try context.writeConditionalDelimiter()
        try transport.writeJSONLeftBracket()
        pushContext(JSONListContext(on: self))
    }

    func writeJsonArrayEnd() throws {
        popContext()
        try transport.writeJSONRightBracket()
    }

    /**
     Read in a JSON string, unescaping as appropriate. Skip reading from the context if skipContext is true.
     */
    func readJsonString(skipContext: Bool) throws -> [UInt8] {
        if (!skipContext) {
            try readDelimiter()
        }
        try readJsonSyntaxChar(bytes: TJSONProtocolConstants.Quote)

        var bytesResult: [UInt8] = []
        // The first half of a surrogate pair, until the second half has been read.
        var highSurrogate: UInt16?
        while (true) {
            if (highSurrogate == nil) {
                try reader.readPlainBytes(into: &bytesResult)
            }
            var ch: UInt8 = try reader.read()
            let escaped = ch == TJSONProtocolConstants.Backslash[0]
            if (escaped) {
                // distinguish between \uXXXX and \?
                ch = try reader.read()
                if (ch == TJSONProtocolConstants.EscSequences[1]) {
                    let wch = try readJsonEscapedCodeUnit()
                    if let high = highSurrogate, try wch.isLowSurrogate() {
                        let pair = String(decoding: [high, wch], as: UTF16.self)
                        bytesResult.append(contentsOf: pair.utf8)
                        highSurrogate = nil
                    } else if try highSurrogate == nil && wch.isHighSurrogate() {
                        highSurrogate = wch
                    } else if highSurrogate == nil, let scalar = UnicodeScalar(wch) {
                        bytesResult.append(contentsOf: String(Character(scalar)).utf8)
                    } else {
                        throw TProtocolError(error: .invalidData, message: "Unpaired surrogate")
                    }
                    continue
                }
            }

            if (highSurrogate != nil) {
                throw TProtocolError(error: .invalidData, message: "Expected low surrogate char")
            }
            if (escaped) { // control chars like \n
                let escape = ch.asCharacter()
                guard let off = TJSONProtocolConstants.EscapeChars.firstIndex(of: escape) else {
                    throw TProtocolError(error: .invalidData, message: "Expected control char")
                }
                ch = TJSONProtocolConstants.EscapeCharValues[off]
            } else if (ch == TJSONProtocolConstants.Quote[0]) {
                break
            }
            bytesResult.append(ch)
        }
        return bytesResult
    }

    /**
     Read the four hex digits of a \uXXXX escape
     */
    private func readJsonEscapedCodeUnit() throws -> UInt16 {
        var value: UInt16 = 0
        for _ in 0..<4 {
            guard let digit = try reader.read().asCharacter().hexDigitValue else {
                throw TProtocolError(error: .invalidData, message: "Expected hex digit")
            }
            value = value << 4 | UInt16(digit)
        }
        return value
    }

    /**
     Read in a sequence of characters that are all valid in JSON numbers. Does not do a complete regex check
     to validate that this is actually a number.
     */
    func readJsonNumericChars() throws -> String {
        var str = ""
        while(true) {
            // A number outside of an array or an object ends with the data.
            do {
                let ch: UInt8 = try reader.peek()
                if (!ch.isJsonNumeric()) {
                    break
                }
                let c = try reader.read()
                str.append(c.asCharacter())
            } catch is TTransportError {
                break
            }
            catch let error {
                throw error
            }
        }
        return str
    }

    /**
     Read in a JSON number.  If the context dictates, read in enclosing quotes.
     */
    func readJsonInteger() throws -> Int64 {
        try readDelimiter()
        let escapeNum = try context.escapeNumbers()
        if (escapeNum) {
            try readJsonSyntaxChar(bytes: TJSONProtocolConstants.Quote)
        }

        let str: String = try readJsonNumericChars()
        if (escapeNum) {
            try readJsonSyntaxChar(bytes: TJSONProtocolConstants.Quote)
        }

        guard let result = Int64(str) else { throw TProtocolError(error: .invalidData, message: "Cannot convert \(str) to Int64") }
        return result
    }

    /// Reads the size of a map, set or list: a negative size, or one that does
    /// not fit in an i32, is invalid data.
    func readJsonContainerSize() throws -> Int32 {
        let count = try readJsonInteger()
        guard count >= 0 else {
            throw TProtocolError(error: .negativeSize, message: "Negative size: \(count)")
        }
        guard let size = Int32(exactly: count) else {
            throw TProtocolError(error: .negativeSize, message: "Size out of range: \(count)")
        }
        return size
    }

    /// Reads a JSON integer into a narrower type: a value that does not fit in
    /// that type is invalid data.
    func readJsonInteger<T: FixedWidthInteger>(as type: T.Type) throws -> T {
        let value = try readJsonInteger()
        guard let result = T(exactly: value) else {
            throw TProtocolError(error: .invalidData,
                                 message: "Value out of range for \(T.self): \(value)")
        }
        return result
    }

    /**
     Read in a JSON double value. Throw if the value is not wrapped in quotes when expected or if wrapped in quotes when not expected.
     */
    func readJsonDouble() throws -> Double {
        try readDelimiter()

        let escapeNum = try context.escapeNumbers()
        let str: String
        if (try reader.peek() == TJSONProtocolConstants.Quote[0]) {
            str = String(decoding: try readJsonString(skipContext: true), as: UTF8.self)
            switch (str) {
            case "NaN": return .nan
            case "Infinity": return .infinity
            case "-Infinity": return -.infinity
            default: break
            }
            if (!escapeNum) {
                throw TProtocolError(error: .invalidData,
                                     message: "Numeric data unexpectedly quoted")
            }
        } else {
            if (escapeNum) {
                try readJsonSyntaxChar(bytes: TJSONProtocolConstants.Quote)
            }
            str = try readJsonNumericChars()
        }

        // Double turns a number that is out of its range into an infinity.
        guard let dub = Double(str), dub.isFinite else {
            throw TProtocolError(error: .invalidData,
                                 message: "Numeric data conversion to double failed")
        }
        return dub
    }

    /**
     Read in a JSON string containing base-64 encoded data and decode it.
     */
    func readJsonBase64() throws -> [UInt8] {
        let b = try readJsonString(skipContext: false)
        var len = b.count
        var off = 0
        var size = 0

        // Reduce len to ignore fill bytes
        while( (len > 0) && (b[len - 1] == "=".asciiBytes()[0]) ) {
            len -= 1
        }
        // Not decoded in place: every write to an array that is also being read copies it.
        var result = [UInt8](repeating: 0, count: len)

        // Read & decode full byte triplets = 4 source bytes
        while (len > 4) {
            // Decode 4 bytes at a time
            TBase64Utils.decode(src: b, srcOff: off, len: 4, dst: &result, dstOff: size)
            off += 4
            len -= 4
            size += 3
        }

        // Don't decode if we hit the end or got a single leftover byte
        // (invalid base64 but legal for skip of reqular string exType)
        if (len > 1) {
            // Decode remainder
            TBase64Utils.decode(src: b, srcOff: off, len: len, dst: &result, dstOff: size)
            size += len - 1
        }

        result.removeLast(result.count - size)
        return result
    }

    func readJsonObjectStart() throws {
        try readDelimiter()
        try readJsonSyntaxChar(bytes: TJSONProtocolConstants.LeftBrace)
        pushContext(JSONPairContext(on: self))
    }

    func readJsonObjectEnd() throws {
        try readJsonSyntaxChar(bytes: TJSONProtocolConstants.RightBrace)
        popContext()
    }

    func readJsonArrayStart() throws {
        try readDelimiter()
        try readJsonSyntaxChar(bytes: TJSONProtocolConstants.LeftBracket)
        pushContext(JSONListContext(on: self))
    }

    func readJsonArrayEnd() throws {
        try readJsonSyntaxChar(bytes: TJSONProtocolConstants.RightBracket)
        popContext()
    }

    // MARK: - TProtocol
    public func readMessageBegin() throws -> (String, TMessageType, Int32) {
        resetContext()
        budget.beginMessage(in: self)
        try readJsonArrayStart()

        let version = try readJsonInteger()
        if (version != TJSONProtocol.Version) {
            throw TProtocolError(error: .badVersion(expected: "\(TJSONProtocol.Version)", got: "\(version)"), message: "Bad version")
        }

        let buf = try readJsonString(skipContext: false)
        guard let name = String(utf8: buf) else {
            throw TProtocolError(error: .invalidData, message: "Invalid message name")
        }
        try name.checkCombiningMarks()
        guard let type = TMessageType(rawValue: try readJsonInteger(as: Int32.self)) else {
            throw TProtocolError(error: .invalidData, message: "Invalid message type")
        }
        let seqID = try readJsonInteger(as: Int32.self)

        return (name, type, seqID)
    }

    public func readMessageEnd() throws {
        try readJsonArrayEnd()
        budget.endMessage()
    }

    public func readStructBegin() throws -> String {
        budget.beginStruct(in: self)
        try readJsonObjectStart()
        return ""
    }

    public func readStructEnd() throws {
        try readJsonObjectEnd()
        isStructComplete = recursionDepth == 1
    }

    public func readFieldBegin() throws -> (String, TType, Int32) {
        let ch = try reader.peek()
        if (ch == TJSONProtocolConstants.RightBrace[0]) {
            return ("", TType.stop, 0)
        }

        let fieldID = try readJsonInteger(as: Int16.self)
        try readJsonObjectStart()
        let fieldName: [UInt8] = try readJsonString(skipContext: false)
        let fieldType: TType = try TType.getTypeIdForTypeName(fieldName)
        guard let name = String(bytes: fieldName, encoding: .utf8) else {
            throw TProtocolError(error: .invalidData, message: "Invalid field name")
        }
        return (name, fieldType, Int32(fieldID))
    }

    public func readFieldEnd() throws {
        try readJsonObjectEnd()
    }

    public func readMapBegin() throws -> (TType, TType, Int32) {
        try readJsonArrayStart()
        let keyTypeName = try readJsonString(skipContext: false)
        let keyType = try TType.getTypeIdForTypeName(keyTypeName)

        let valueTypeName = try readJsonString(skipContext: false)
        let valueType = try TType.getTypeIdForTypeName(valueTypeName)

        let count = try readJsonContainerSize()

        let entrySize = getMinSerializedSize(keyType) + getMinSerializedSize(valueType)
        try budget.checkContainer(count, elementSize: entrySize, in: self)
        try readJsonObjectStart()
        return (keyType, valueType, count)
    }

    public func readMapEnd() throws {
        try readJsonObjectEnd()
        try readJsonArrayEnd()
    }

    public func readSetBegin() throws -> (TType, Int32) {
        try readJsonArrayStart()

        let elementTypeName = try readJsonString(skipContext: false)
        let elementType = try TType.getTypeIdForTypeName(elementTypeName)

        let count = try readJsonContainerSize()

        try budget.checkContainer(count, elementSize: getMinSerializedSize(elementType), in: self)

        return (elementType, count)
    }

    public func readSetEnd() throws {
        try readJsonArrayEnd()
    }

    public func readListBegin() throws -> (TType, Int32) {
        try readJsonArrayStart()

        let elementTypeName = try readJsonString(skipContext: false)
        let elementType = try TType.getTypeIdForTypeName(elementTypeName)

        let count = try readJsonContainerSize()

        try budget.checkContainer(count, elementSize: getMinSerializedSize(elementType), in: self)
        return (elementType, count)
    }

    public func readListEnd() throws {
        try readJsonArrayEnd()
    }

    public func read() throws -> String {
        let buf = try readJsonString(skipContext: false)
        guard let str = String(utf8: buf) else {
            throw TProtocolError(error: .invalidData, message: "Cannot convert bytes to string")
        }
        try keyReading?.check(str)
        return str
    }

    public func read() throws -> Bool {
        let intValue = try readJsonInteger()
        return intValue == 0 ? false : true
    }

    public func read() throws -> UInt8 {
        return try readJsonInteger(as: UInt8.self)
    }

    public func read() throws -> Int8 {
        return try readJsonInteger(as: Int8.self)
    }

    public func read() throws -> Int16 {
        return try readJsonInteger(as: Int16.self)
    }

    public func read() throws -> Int32 {
        return try readJsonInteger(as: Int32.self)
    }

    public func read() throws -> Int64 {
        return try readJsonInteger()
    }

    public func read() throws -> Double {
        let value = try readJsonDouble()
        keyReading?.count(value)
        return value
    }

    public func read() throws -> Data {
        let base64Bytes = try readJsonBase64()
        return Data(bytes: base64Bytes, count: base64Bytes.count)
    }

    public func read() throws -> UUID {
        let buf = try readJsonString(skipContext: false)
        guard let id = String(bytes: buf, encoding: .utf8) else {
            throw TProtocolError(error: .invalidData, message: "Cannot convert bytes to string")
        }
        // Foundation can take a sign, a space or "0x" for a digit: compare with what it has read.
        guard let uuid = UUID(uuidString: id), uuid.uuidString == id.uppercased() else {
            throw TProtocolError(error: .invalidData, message: "Cannot convert string to uuid")
        }
        return uuid
    }

    public func writeMessageBegin(name: String, type messageType: TMessageType, sequenceID: Int32) throws {
        resetContext()
        try writeJsonArrayStart()
        try writeJsonInteger(num: Int64(TJSONProtocol.Version))

        guard let nameData = name.data(using: .utf8) else {
            throw TProtocolError(error: .invalidData, message: "Cannot convert message name to bytes data")
        }
        try writeJsonString(bytes: [UInt8] (nameData))

        try writeJsonInteger(num: Int64(messageType.rawValue))
        try writeJsonInteger(num: Int64(sequenceID))
    }

    public func writeMessageEnd() throws {
        try writeJsonArrayEnd()
    }

    public func writeStructBegin(name: String) throws {
        try writeJsonObjectStart()
    }

    public func writeStructEnd() throws {
        try writeJsonObjectEnd()
        isStructComplete = recursionDepth == 1
    }

    public func writeFieldBegin(name: String, type fieldType: TType, fieldID: Int32) throws {
        try writeJsonInteger(num: Int64(fieldID))

        try writeJsonObjectStart()

        let fieldTypeName = try fieldType.getTypeNameForTypeId()
        try writeJsonString(bytes: fieldTypeName)
    }

    public func writeFieldStop() throws {
        // Nop
    }

    public func writeFieldEnd() throws {
        try writeJsonObjectEnd()
    }

    public func writeMapBegin(keyType: TType, valueType: TType, size: Int32) throws {
        try writeJsonArrayStart()

        let mapKeyTypeName = try keyType.getTypeNameForTypeId()
        try writeJsonString(bytes: mapKeyTypeName)

        let mapValueTypeName = try valueType.getTypeNameForTypeId()
        try writeJsonString(bytes: mapValueTypeName)

        try writeJsonInteger(num: Int64(size))

        try writeJsonObjectStart()
    }

    public func writeMapEnd() throws {
        try writeJsonObjectEnd()
        try writeJsonArrayEnd()
    }

    public func writeSetBegin(elementType: TType, size: Int32) throws {
        try writeJsonArrayStart()

        let elementTypeName = try elementType.getTypeNameForTypeId()
        try writeJsonString(bytes: elementTypeName)

        try writeJsonInteger(num: Int64(size))
    }

    public func writeSetEnd() throws {
        try writeJsonArrayEnd()
    }

    public func writeListBegin(elementType: TType, size: Int32) throws {
        try writeJsonArrayStart()

        let elementTypeName = try elementType.getTypeNameForTypeId()
        try writeJsonString(bytes: elementTypeName)

        try writeJsonInteger(num: Int64(size))
    }

    public func writeListEnd() throws {
        try writeJsonArrayEnd()
    }

    public func write(_ value: String) throws {
        guard let strData = value.data(using: .utf8) else {
            throw TProtocolError(error: .invalidData, message: "Cannot convert string value to bytes data")
        }

        try writeJsonString(bytes: [UInt8](strData))
    }

    public func write(_ value: Bool) throws {
        try writeJsonInteger(num: value ? 1 : 0)
    }

    public func write(_ value: UInt8) throws {
        try writeJsonInteger(num: Int64(value))
    }

    public func write(_ value: Int8) throws {
        try writeJsonInteger(num: Int64(value))
    }

    public func write(_ value: Int16) throws {
        try writeJsonInteger(num: Int64(value))
    }

    public func write(_ value: Int32) throws {
        try writeJsonInteger(num: Int64(value))
    }

    public func write(_ value: Int64) throws {
        try writeJsonInteger(num: value)
    }

    public func write(_ value: Double) throws {
        try writeJsonDouble(num: value)
    }

    public func write(_ value: Data) throws {
        try writeJsonBase64(bytes: [UInt8](value))
    }

    public func write(_ value: UUID) throws {
        // The canonical form is lowercase; Foundation's uuidString is uppercase.
        guard let strData = value.uuidString.lowercased().data(using: .utf8) else {
            throw TProtocolError(error: .invalidData, message: "Cannot convert UUID value to bytes data")
        }

        try writeJsonString(bytes: [UInt8](strData))
    }

    // MARK: - Private functions
    /// Reads what separates the next value from the one before it.
    private func readDelimiter() throws {
        budget.beginValue(in: self)
        try context.readConditionalDelimiter()
    }

    /// Reads the next byte of the input.
    fileprivate func readByte() throws -> UInt8 {
        try budget.take(1, in: self)
        guard let byte = try transport.readAll(size: 1).first else {
            throw TTransportError(error: .endOfFile)
        }
        return byte
    }

    /// Reads the bytes of a string up to its end or the next escape, as far as the transport has
    /// them in memory.
    fileprivate func readPlainBytes(into result: inout [UInt8]) throws {
        guard let lender = lender, budget.bytesLeft > 0 else { return }
        let quote = TJSONProtocolConstants.Quote[0], backslash = TJSONProtocolConstants.Backslash[0]
        let count = lender.borrow(size: budget.bytesLeft).withUnsafeBytes { bytes -> Int in
            var count = 0
            while (count < bytes.count && bytes[count] != quote && bytes[count] != backslash) {
                count += 1
            }
            result.append(contentsOf: UnsafeRawBufferPointer(rebasing: bytes[..<count]))
            return count
        }
        if (count > 0) {
            try budget.take(count, in: self)
            lender.consume(size: count)
        }
    }

    /// The fewest bytes that a value of a type takes
    private func getMinSerializedSize(_ type: TType) -> Int {
        switch(type) {
        case .stop, .void, .bool, .i8, .i16, .i32, .i64, .double: return 1
        case .string, .struct, .map, .set, .list: return 2 // empty object
        case .uuid: return 36
        }
    }

    // MARK: - TJSONProtocol inner classes
    /*
     Base class for tracking JSON contexts that may require
     inserting/reading additional JSON syntax characters
     This base context does nothing
     */
    class JSONBaseContext {
        // Unowned, since the protocol owns its contexts and its reader.
        unowned let proto: TJSONProtocol

        init(on proto: TJSONProtocol) {
            self.proto = proto
        }

        func writeConditionalDelimiter() throws {
        }

        func readConditionalDelimiter() throws {
        }

        func escapeNumbers() -> Bool {
            return false
        }
    }

    /*
     Context for JSON lists. will insert/read commas before each item except for the first one
     */
    class JSONListContext: JSONBaseContext {
        private var first: Bool = true

        override init(on proto: TJSONProtocol) {
            super.init(on: proto)
        }

        override func writeConditionalDelimiter() throws {
            if (first) {
                first = false
            } else {
                try proto.transport.writeJSONComma()
            }
        }

        override func readConditionalDelimiter() throws {
            if (first) {
                first = false
            } else {
                try proto.readJsonSyntaxChar(bytes: TJSONProtocolConstants.Comma)
            }
        }
    }

    /*
     Context for JSON records. Will insert/read colons before the value portion of each record pair,
     and commas before each key except the first. In addition, will indicate that numbers in the key position
     need to be escaped in quotes (since JSON keys must be strings).
     */
    class JSONPairContext : JSONBaseContext {
        private var colon: Bool = true
        private var first: Bool = true

        override init(on proto: TJSONProtocol) {
            super.init(on: proto)
        }

        override func writeConditionalDelimiter() throws {
            if (first) {
                first = false
                colon = true
            } else {
                if (colon) {
                    try proto.transport.writeJSONColon()
                } else {
                    try proto.transport.writeJSONComma()
                }
                self.colon = !self.colon
            }
        }

        override func readConditionalDelimiter() throws {
            if (first) {
                first = false
                colon = true
            } else {
                try proto.readJsonSyntaxChar(bytes: colon ? TJSONProtocolConstants.Colon : TJSONProtocolConstants.Comma)
                self.colon = !self.colon
            }
        }

        override func escapeNumbers() -> Bool {
            return colon
        }
    }

    class JSONContextStack {
        private var items: [JSONBaseContext] = []

        func peek() -> JSONBaseContext {
            guard let topElement = items.first else { fatalError("This stack is empty.") }
            return topElement
        }

        func pop() -> JSONBaseContext {
            return items.removeFirst()
        }

        func push(_ element: JSONBaseContext) {
            items.insert(element, at: 0)
        }

        func clear() {
            items.removeAll()
        }

        func isEmpty() -> Bool {
            return items.count == 0
        }
    }

    class LookaheadReader {
        private var byteData: UInt8?
        private var hasData: Bool = false
        unowned let proto: TJSONProtocol

        init(on proto: TJSONProtocol) {
            self.proto = proto
        }

        func read() throws -> UInt8 {
            if (hasData) {
                hasData = false
            } else {
                byteData = try proto.readByte()
            }
            if let byte = byteData {
                return byte
            }
            throw TProtocolError(error: .invalidData, message: "Reader does not have data to read")
        }

        func readPlainBytes(into result: inout [UInt8]) throws {
            if (!hasData) {
                try proto.readPlainBytes(into: &result)
            }
        }

        func peek() throws -> UInt8 {
            if (!hasData) {
                byteData = try proto.readByte()
                hasData = true
            }
            if let byte = byteData {
                return byte
            }
            throw TProtocolError(error: .invalidData, message: "Reader does not have data to peek")
        }
    }
}

// MARK: TJSONProtocolConstants
/**
 TJSONProtocol Constants properties/fields
 */
public struct TJSONProtocolConstants {
    public static let Comma: [UInt8] = ",".asciiBytes()
    public static let Colon: [UInt8] = ":".asciiBytes()
    public static let LeftBrace: [UInt8] = "{".asciiBytes()
    public static let RightBrace: [UInt8] = "}".asciiBytes()
    public static let LeftBracket: [UInt8] = "[".asciiBytes()
    public static let RightBracket: [UInt8] = "]".asciiBytes()
    public static let Quote: [UInt8] = "\"".asciiBytes()
    public static let Backslash: [UInt8] = "\\".asciiBytes()

    public static let JsonCharTable: [UInt8] = [
        0, 0, 0, 0, 0, 0, 0, 0, b, t, n, 0, f, r, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        1, 1, qt, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
    ]

    // What follows the backslash of an escape, and what it stands for:
    // \b -> \u{0008}
    // \f -> \u{000C}
    public static let EscapeChars: [Character] = ["\"", "\\", "/", "b", "f", "n", "r", "t"]
    public static let EscapeCharValues: [UInt8] = "\"\\/\u{0008}\u{000C}\n\r\t".asciiBytes()
    public static let EscSequences: [UInt8] = "\\u00".asciiBytes()
    static let NumberBytes: [UInt8] = "+-.0123456789Ee".asciiBytes()

    public struct TypeNames {
        public static let NameBool: [UInt8] = "tf".asciiBytes()
        public static let NameByte: [UInt8] = "i8".asciiBytes()
        public static let NameI16: [UInt8] = "i16".asciiBytes()
        public static let NameI32: [UInt8] = "i32".asciiBytes()
        public static let NameI64: [UInt8] = "i64".asciiBytes()
        public static let NameDouble: [UInt8] = "dbl".asciiBytes()
        public static let NameStruct: [UInt8] = "rec".asciiBytes()
        public static let NameString: [UInt8] = "str".asciiBytes()
        public static let NameMap: [UInt8] = "map".asciiBytes()
        public static let NameList: [UInt8] = "lst".asciiBytes()
        public static let NameSet: [UInt8] = "set".asciiBytes()
        public static let NameUuid: [UInt8] = "uid".asciiBytes()
    }

    // MARK: private fields helpers
    private static let b: UInt8 = "b".asciiBytes()[0]
    private static let t: UInt8 = "t".asciiBytes()[0]
    private static let n: UInt8 = "n".asciiBytes()[0]
    private static let f: UInt8 = "f".asciiBytes()[0]
    private static let r: UInt8 = "r".asciiBytes()[0]
    private static let qt: UInt8 = "\"".asciiBytes()[0]
}

// MARK: Extensions
extension String {
    public func asciiBytes() -> [UInt8] {
        var result: [UInt8] = []
        for char in self {
            result.append(char.asciiValue!)
        }
        return result
    }

    subscript(offset: Int) -> Character {
        self[index(startIndex, offsetBy: offset)]
    }
}

extension Character {
    public func asciiByte() -> UInt8 {
       return self.asciiValue!
    }
}

extension UInt8 {
    /**
     Convert a byte containing a hex value to its corresponding hex character
     */
    public func toHexChar() -> UInt8 {
        var value = self & 0x0F
        if (value < 10) {
            let zeroChar = Character("0").asciiValue!
            return value + zeroChar
        }
        value -= 10
        let aChar = Character("a").asciiValue!
        return value + aChar
    }

    public func isJsonNumeric() -> Bool {
        return TJSONProtocolConstants.NumberBytes.contains(self)
    }

    public func asCharacter() -> Character {
        let scalar = UnicodeScalar(self)
        return Character(scalar)
    }
}

extension UInt16 {
    public func isHighSurrogate() throws -> Bool {
        let wch = self
        if let d800 = UInt16("D800", radix: 16),
           let dbff = UInt16("DBFF", radix: 16) {
            return wch >= d800 && wch <= dbff
        } else {
            throw TProtocolError(error: .invalidData, message: "isHighSurrogate failed")
        }
    }

    public func isLowSurrogate() throws -> Bool{
        let wch = self
        if let dc00 = UInt16("DC00", radix: 16),
           let dfff = UInt16("DFFF", radix: 16) {
            return wch >= dc00 && wch <= dfff
        } else {
            throw TProtocolError(error: .invalidData, message: "isLowSurrogate failed")
        }
    }
}

extension TType {
    public static func getTypeIdForTypeName(_ name: [UInt8]) throws -> TType {
        var result = TType.stop
        if (name.count > 1) {
            switch(name[0]) {
            case "t".asciiBytes()[0]:
                result = TType.bool
            case "i".asciiBytes()[0]:
                switch(name[1]) {
                case "8".asciiBytes()[0]:
                    result = TType.i8
                case "1".asciiBytes()[0]:
                    result = TType.i16
                case "3".asciiBytes()[0]:
                    result = TType.i32
                case "6".asciiBytes()[0]:
                    result = TType.i64
                default:
                    result = TType.stop
                }
            case "d".asciiBytes()[0]:
                result = TType.double
            case "l".asciiBytes()[0]:
                result = TType.list
            case "m".asciiBytes()[0]:
                result = TType.map
            case "r".asciiBytes()[0]:
                result = TType.struct
            case "s".asciiBytes()[0]:
                if (name[1] == "t".asciiBytes()[0]) {
                    result = TType.string
                } else if (name[1] == "e".asciiBytes()[0]) {
                    result = TType.set
                }
            case "u".asciiBytes()[0]:
                result = TType.uuid
            default:
                result = TType.stop
            }
        }

        if (result == TType.stop) {
            throw TProtocolError(error: .notImplemented, message: "Unrecognized exType")
        }

        return result
    }

    public func getTypeNameForTypeId() throws -> [UInt8] {
        let typeId = self
        switch(typeId) {
        case .bool:
            return TJSONProtocolConstants.TypeNames.NameBool
        case .i8:
            return TJSONProtocolConstants.TypeNames.NameByte
        case .i16:
            return TJSONProtocolConstants.TypeNames.NameI16
        case .i32:
            return TJSONProtocolConstants.TypeNames.NameI32
        case .i64:
            return TJSONProtocolConstants.TypeNames.NameI64
        case .double:
            return TJSONProtocolConstants.TypeNames.NameDouble
        case .string:
            return TJSONProtocolConstants.TypeNames.NameString
        case .struct:
            return TJSONProtocolConstants.TypeNames.NameStruct
        case .map:
            return TJSONProtocolConstants.TypeNames.NameMap
        case .set:
            return TJSONProtocolConstants.TypeNames.NameSet
        case .list:
            return TJSONProtocolConstants.TypeNames.NameList
        case .uuid:
            return TJSONProtocolConstants.TypeNames.NameUuid
        default:
            throw TProtocolError(error: .invalidData, message: "TypeId: \(typeId) does not have mapping Name")
        }
    }
}

extension TTransport {
    func writeJSONColon() throws {
        try self.write(data: Data(bytes: TJSONProtocolConstants.Colon, count: TJSONProtocolConstants.Colon.count))
    }

    func writeJSONComma() throws {
        try self.write(data: Data(bytes: TJSONProtocolConstants.Comma, count: TJSONProtocolConstants.Comma.count))
    }

    func writeJSONQuote() throws {
        try self.write(data: Data(bytes: TJSONProtocolConstants.Quote, count: TJSONProtocolConstants.Quote.count))
    }

    func writeJSONLeftBrace() throws {
        try self.write(data: Data(bytes: TJSONProtocolConstants.LeftBrace, count: TJSONProtocolConstants.LeftBrace.count))
    }

    func writeJSONRightBrace() throws {
        try self.write(data: Data(bytes: TJSONProtocolConstants.RightBrace, count: TJSONProtocolConstants.RightBrace.count))
    }

    func writeJSONLeftBracket() throws {
        try self.write(data: Data(bytes: TJSONProtocolConstants.LeftBracket, count: TJSONProtocolConstants.LeftBracket.count))
    }

    func writeJSONRightBracket() throws {
        try self.write(data: Data(bytes: TJSONProtocolConstants.RightBracket, count: TJSONProtocolConstants.RightBracket.count))
    }
}
