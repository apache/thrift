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
import Gen_codegen_NameClashTest
import Thrift
import XCTest

private final class ArgumentsHandler: Arguments {
  func call(args: Swift.Int32, outProtocol: Swift.Int32, inProtocol: Swift.Int32,
            result: Swift.Int32, send_call: Swift.Int32, recv_call: Swift.Int32,
            transport: Swift.Int32, proto: Swift.Int32, factory: Swift.Int32,
            completion: Swift.Int32, error: Swift.Int32,
            _outProtocol: Swift.Int32, sequenceID: Swift.Int32) throws -> Swift.Int32 {
    let numbers = [args, outProtocol, inProtocol, result, send_call, recv_call, transport, proto,
                   factory, completion, error, _outProtocol, sequenceID]
    // Every argument has arrived at its place.
    return numbers == Array(1...13) ? 0 : 1
  }

  func nothing(data: Gen_codegen_NameClashTest.Data,
               string: Gen_codegen_NameClashTest.String) throws -> Gen_codegen_NameClashTest.Void {
    throw Gen_codegen_NameClashTest.Error(message: string.text)
  }

  func notify(completion: Gen_codegen_NameClashTest.Bool, hashValue: Swift.String) throws {}
}

final class NameClashTests: XCTestCase {
  private func roundTrip<T: TStruct>(_ value: T) throws -> T {
    let written = TMemoryBufferTransport()
    try value.write(to: TBinaryProtocol(on: written))
    return try T.read(from: TBinaryProtocol(on: TMemoryBufferTransport(
      readBuffer: written.writeBuffer)))
  }

  func testTypes() throws {
    let data = Gen_codegen_NameClashTest.Data(bytes: Foundation.Data([1, 2]))
    let string = Gen_codegen_NameClashTest.String(text: "x", data: data, number: 1.5)
    XCTAssertEqual(try roundTrip(string), string)
    XCTAssertEqual(data.values["a"], Foundation.Data([0x62]))
    let void = Gen_codegen_NameClashTest.Void(id: Foundation.UUID())
    XCTAssertEqual(try roundTrip(void), void)
    XCTAssertEqual(void.number, 5)
  }

  func testMembers() throws {
    let members = Members(description: "d", hash: 2, hasher: 3, String: 4, desc: 5, lhs: 6,
                          proto: 7, read: 8, thriftType: 9, hashValue: "h")
    XCTAssertEqual(try roundTrip(members), members)
    // Every Hashable has a hashValue of its own.
    XCTAssertEqual(members.hashValue_, "h")
    XCTAssertEqual("\(members)".prefix(24), "Members(description=d, h")
    XCTAssertNotEqual(members, Members(description: "d", hash: 2, hasher: 9, String: 4, desc: 5,
                                       lhs: 6, proto: 7, read: 8, thriftType: 9, hashValue: "h"))
    let union = MemberUnion.description(val: "x")
    XCTAssertEqual(try roundTrip(union), union)
    XCTAssertEqual("\(union)", "MemberUnion.description(val: x)")
  }

  func testMembersNamedLikeTheirTypes() throws {
    for value in [content.content(val: .text(val: "x")), .MemberUnion(val: .ret(val: 1))] {
      XCTAssertEqual(try roundTrip(value), value)
    }
  }

  func testNamesThatDifferInCase() {
    XCTAssertEqual(FOO_IN_CAPITALS, Case.FOO)
    XCTAssertEqual(FOO_IN_SMALL_LETTERS, Case.foo)
    XCTAssertEqual(Case.bar.rawValue, 3)
    XCTAssertEqual(number, 1)
    XCTAssertEqual(Number, 2)
    XCTAssertEqual(data, "x")
  }

  func testArguments() throws {
    let transport = ProcessorTransport(processor: ArgumentsProcessor(service: ArgumentsHandler()))
    let client = ArgumentsClient(inoutProtocol: TBinaryProtocol(on: transport))
    XCTAssertEqual(try client.call(args: 1, outProtocol: 2, inProtocol: 3, result: 4, send_call: 5,
                                   recv_call: 6, transport: 7, proto: 8, factory: 9,
                                   completion: 10, error: 11, _outProtocol: 12, sequenceID: 13), 0)
    let data = Gen_codegen_NameClashTest.Data(bytes: Foundation.Data())
    let string = Gen_codegen_NameClashTest.String(text: "x", number: 0)
    XCTAssertThrowsError(try client.nothing(data: data, string: string)) { error in
      XCTAssertEqual((error as? Gen_codegen_NameClashTest.Error)?.message, "x")
    }
  }
}
