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
import Gen_codegen_CodegenTest
import Gen_test_Recursive
import Thrift
import XCTest

private final class RecursiveHandler: TestService {
  func echoTree(tree: RecTree) throws -> RecTree { return tree }
  func echoList(lst: RecList) throws -> RecList { return lst }
  func echoCoRec(item: CoRec) throws -> CoRec { throw CoError(other: CoError2(other: nil)) }
  func echoCoUnion(item: CoUnion) throws -> CoUnion { return item }
}

/// Types that contain themselves: they can be constructed, written and read.
final class RecursiveTypeTests: XCTestCase {
  private func assertRoundTrip<T: TStruct & Equatable>(_ value: T, _ hex: String,
                                                       line: UInt = #line) throws {
    let written = TMemoryBufferTransport()
    try value.write(to: TBinaryProtocol(on: written))
    XCTAssertEqual(written.writeBuffer.map { String(format: "%02x", $0) }.joined(), hex,
                   line: line)
    let read = TMemoryBufferTransport(readBuffer: written.writeBuffer)
    XCTAssertEqual(try T.read(from: TBinaryProtocol(on: read)), value, line: line)
  }

  // The bytes are the ones that the Python library writes for the same values.

  func testList() throws {
    try assertRoundTrip(RecList(item: 1), "060003000100")
    try assertRoundTrip(RecList(nextitem: RecList(nextitem: nil, item: 2), item: 1),
                        "0c0001060003000200060003000100")
  }

  func testTree() throws {
    try assertRoundTrip(RecTree(children: [RecTree(children: [], item: 2)], item: 1),
                        "0f00010c000000010f00010c00000000060002000200060002000100")
  }

  func testMutuallyRecursiveStructs() throws {
    try assertRoundTrip(CoRec(), "00")
    try assertRoundTrip(CoRec(other: CoRec2(other: CoRec())), "0c00010c0001000000")
  }

  func testMutuallyRecursiveExceptions() throws {
    try assertRoundTrip(CoError(), "00")
    try assertRoundTrip(CoError(other: CoError2(other: CoError())), "0c00010c0001000000")
  }

  func testListOfRecursiveStructs() throws {
    try assertRoundTrip(VectorTest(lister: [RecList(item: 1), RecList(item: 2)]),
                        "0f00010c0000000206000300010006000300020000")
  }

  func testUnion() throws {
    try assertRoundTrip(RecursiveUnion.nested(val: .nested(val: .leaf(val: 5))),
                        "0c00020c0002080001000000050000" + "00")
    try assertRoundTrip(RecursiveUnion.nestedList(val: [.leaf(val: 5)]),
                        "0f00030c00000001080001000000050000")
    let holder = RecursiveUnionHolder(value: .holder(val: .init(value: .leaf(val: 5))))
    try assertRoundTrip(holder, "0c00010c00040c000108000100000005000000" + "00")
  }

  func testFieldThatDoesNotNeedToBeOptionalIsNot() throws {
    let child = NullableChild(parent: NullableParent(child: nil))
    let parent: NullableParent = child.parent
    XCTAssertNil(parent.child)
    try assertRoundTrip(child, "0c00010000")
  }

  func testRequiredFieldStaysRequired() throws {
    let child = RequiredChild(parent: RequiredParent(child: nil, number: 5))
    let parent: RequiredParent = child.parent
    XCTAssertNil(parent.child)
    try assertRoundTrip(child, "0c0001080002000000050000")
  }

  func testService() throws {
    let processor = TestServiceProcessor(service: RecursiveHandler())
    let transport = ProcessorTransport(processor: processor)
    let client = TestServiceClient(inoutProtocol: TBinaryProtocol(on: transport))

    let list = RecList(nextitem: RecList(item: 2), item: 1)
    XCTAssertEqual(try client.echoList(lst: list), list)
    XCTAssertThrowsError(try client.echoCoRec(item: CoRec())) { error in
      XCTAssertEqual(error as? CoError, CoError(other: CoError2()))
    }
  }
}
