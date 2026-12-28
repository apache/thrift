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
import Thrift
import XCTest

private struct HandlerFailure: Error {}

private final class OnewayHandler: OnewayService {
  var texts: [String] = []

  func notify(text: String) throws {
    texts.append(text)
    if text == "fail" {
      throw HandlerFailure()
    }
    if text == "transport" {
      throw TTransportError(error: .notOpen, message: text)
    }
  }

  func notifications() throws -> Int32 {
    return Int32(texts.count)
  }
}

private final class ExtendedHandler: NothingAddedService {
  var texts: [String] = []

  func inherited(number: Int32) throws -> Int32 {
    if number < 0 {
      throw BaseError(reason: "negative")
    }
    return number + 1
  }

  func inheritedOneway(text: String) throws {
    texts.append(text)
  }

  func middle(text: String) throws -> String {
    return text.uppercased()
  }

  func own() throws -> Int32 {
    return Int32(texts.count)
  }
}

private final class FailingHandler: FailingService {
  func fail(how: String) throws -> Int32 {
    try failVoid(how: how)
    return 1
  }

  func failVoid(how: String) throws {
    switch how {
    case "declared": throw BaseError(reason: how)
    case "undeclared": throw HandlerFailure()
    case "application": throw TApplicationError(error: .unsupportedClientType, message: how)
    case "protocol": throw TProtocolError(error: .invalidData, message: how)
    case "transport": throw TTransportError(error: .notOpen, message: how)
    default: break
    }
  }
}

final class ProcessorTests: XCTestCase {
  func testOnewayFunctionCallsTheHandlerAndWritesNoReply() throws {
    let handler = OnewayHandler()
    let transport = ProcessorTransport(processor: OnewayServiceProcessor(service: handler))
    let client = OnewayServiceClient(inoutProtocol: TBinaryProtocol(on: transport))

    try client.notify(text: "hello")

    XCTAssertEqual(handler.texts, ["hello"])
    XCTAssertEqual(transport.lastReply, Data())
    XCTAssertEqual(try client.notifications(), 1)
  }

  func testErrorInOnewayHandlerWritesNoReply() throws {
    let handler = OnewayHandler()
    let transport = ProcessorTransport(processor: OnewayServiceProcessor(service: handler))
    let client = OnewayServiceClient(inoutProtocol: TBinaryProtocol(on: transport))

    XCTAssertNoThrow(try client.notify(text: "fail"))

    XCTAssertEqual(transport.lastReply, Data())
    XCTAssertEqual(try client.notifications(), 1)
  }

  func testTransportErrorInOnewayHandlerEndsTheConnection() throws {
    let transport = ProcessorTransport(processor: OnewayServiceProcessor(service: OnewayHandler()))
    let client = OnewayServiceClient(inoutProtocol: TBinaryProtocol(on: transport))

    // ProcessorTransport passes on what process(on:outProtocol:) throws.
    XCTAssertThrowsError(try client.notify(text: "transport")) { error in
      XCTAssertTrue(error is TTransportError, "\(error)")
    }
  }

  func testUnknownFunctionIsAnsweredUnlessTheCallIsOneway() throws {
    let transport = ProcessorTransport(processor: OnewayServiceProcessor(service: OnewayHandler()))
    let proto = TBinaryProtocol(on: transport)
    func call(_ type: TMessageType) throws {
      try proto.writeMessageBegin(name: "unknown", type: type, sequenceID: 7)
      try proto.writeStructBegin(name: "")
      try proto.writeFieldValue("text", name: "", type: .string, id: 1)
      try proto.writeFieldStop()
      try proto.writeStructEnd()
      try proto.writeMessageEnd()
      try transport.flush()
    }

    try call(.oneway)
    XCTAssertEqual(transport.lastReply, Data())

    try call(.call)
    let (name, type, sequenceID) = try proto.readMessageBegin()
    XCTAssertEqual(name, "unknown")
    XCTAssertEqual(type, .exception)
    XCTAssertEqual(sequenceID, 7)
    let error = try proto.readException()
    XCTAssertEqual(error.error.thriftErrorCode,
                   TApplicationError.Code.unknownMethod(methodName: nil).thriftErrorCode)
  }

  func testProcessorCallsTheFunctionsOfExtendedServices() throws {
    let handler = ExtendedHandler()
    let transport = ProcessorTransport(processor: ExtendedServiceProcessor(service: handler))
    let client = ExtendedServiceClient(inoutProtocol: TBinaryProtocol(on: transport))

    XCTAssertEqual(try client.inherited(number: 1), 2)
    XCTAssertThrowsError(try client.inherited(number: -1)) { error in
      XCTAssertEqual(error as? BaseError, BaseError(reason: "negative"))
    }
    try client.inheritedOneway(text: "hello")
    XCTAssertEqual(handler.texts, ["hello"])
    XCTAssertEqual(try client.middle(text: "abc"), "ABC")
    XCTAssertEqual(try client.own(), 1)
  }

  func testProcessorOfAServiceThatAddsNoFunctions() throws {
    let processor = NothingAddedServiceProcessor(service: ExtendedHandler())
    let transport = ProcessorTransport(processor: processor)
    let client = NothingAddedServiceClient(inoutProtocol: TBinaryProtocol(on: transport))

    XCTAssertEqual(try client.inherited(number: 1), 2)
    XCTAssertEqual(try client.own(), 0)
  }

  private func failingClient() -> FailingServiceClient {
    let processor = FailingServiceProcessor(service: FailingHandler())
    let transport = ProcessorTransport(processor: processor)
    return FailingServiceClient(inoutProtocol: TBinaryProtocol(on: transport))
  }

  func testDeclaredErrorIsAnsweredWithTheResult() throws {
    let client = failingClient()

    XCTAssertThrowsError(try client.fail(how: "declared")) { error in
      XCTAssertEqual(error as? BaseError, BaseError(reason: "declared"))
    }
    XCTAssertEqual(try client.fail(how: ""), 1)
  }

  func testUndeclaredErrorIsAnsweredWithAnInternalError() throws {
    let client = failingClient()
    func expectInternalError(_ function: String, _ call: () throws -> Void) {
      XCTAssertThrowsError(try call()) { error in
        let expected = TApplicationError(error: .internalError,
                                         message: "Internal error processing \(function)")
        XCTAssertEqual(error as? TApplicationError, expected, "\(error)")
      }
    }

    expectInternalError("fail") { _ = try client.fail(how: "undeclared") }
    expectInternalError("fail") { _ = try client.fail(how: "protocol") }
    expectInternalError("failVoid") { try client.failVoid(how: "undeclared") }
    expectInternalError("failVoid") { try client.failVoid(how: "declared") }
    // The connection stays usable.
    XCTAssertEqual(try client.fail(how: ""), 1)
  }

  func testApplicationErrorOfTheHandlerIsAnsweredAsItIs() throws {
    let client = failingClient()

    XCTAssertThrowsError(try client.fail(how: "application")) { error in
      XCTAssertEqual(error as? TApplicationError,
                     TApplicationError(error: .unsupportedClientType, message: "application"))
    }
    XCTAssertEqual(try client.fail(how: ""), 1)
  }

  func testTransportErrorOfTheHandlerEndsTheConnection() throws {
    // ProcessorTransport passes on what process(on:outProtocol:) throws.
    XCTAssertThrowsError(try failingClient().fail(how: "transport")) { error in
      XCTAssertTrue(error is TTransportError, "\(error)")
    }
  }
}
