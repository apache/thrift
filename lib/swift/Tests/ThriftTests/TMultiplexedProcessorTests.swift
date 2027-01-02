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

private protocol CalculatorService { }

private class Calculator: CalculatorService { }

private class CalculatorProcessor: TProcessor {
  private let service: CalculatorService

  init(service: CalculatorService) {
    self.service = service
  }

  var processCalled = false
  func process(on inProtocol: TProtocol, outProtocol: TProtocol) throws {
    processCalled = true
  }
}

/// Reads the header of a message, as the generated processors do.
private class HeaderProcessor: TProcessor {
  var header: (name: String, type: TMessageType, sequenceID: Int32)?

  func process(on inProtocol: TProtocol, outProtocol: TProtocol) throws {
    header = try inProtocol.readMessageBegin()
  }
}

class TMultiplexedProcessorTests: XCTestCase {

  let sut = MultiplexedProcessor()
  var transport: TMemoryBufferTransport = TMemoryBufferTransport { $0.reset(readBuffer: $1) }
  lazy var proto = TMultiplexedProtocol<TCompactProtocol>(on: transport)

  override func setUp() {
    super.setUp()
    transport.reset()
  }

  override func tearDown() {
    super.tearDown()
    transport.reset()
  }

  /// Checks that a message gets an exception for an answer, and that nothing of it is left.
  private func assertAnswer(to name: String, type: TMessageType, is code: TApplicationError.Code,
                            file: StaticString = #filePath, line: UInt = #line) throws {
    let input = TMemoryBufferTransport { $0.reset(readBuffer: $1) }
    let inProtocol = TBinaryProtocol(on: input)
    try inProtocol.writeMessageBegin(name: name, type: type, sequenceID: 7)
    try inProtocol.writeFieldValue("a", name: "argument", type: .string, id: 1)
    try inProtocol.writeFieldStop()
    try input.flush()
    let output = TMemoryBufferTransport { $0.reset(readBuffer: $1) }
    let outProtocol = TBinaryProtocol(on: output)
    try sut.process(on: inProtocol, outProtocol: outProtocol)
    XCTAssertEqual(input.bytesRemainingInBuffer, 0, file: file, line: line)

    let answer = try outProtocol.readMessageBegin()
    XCTAssertEqual(answer.0, name, file: file, line: line)
    XCTAssertEqual(answer.1, .exception, file: file, line: line)
    XCTAssertEqual(answer.2, 7, file: file, line: line)
    let error = try TApplicationError.read(from: outProtocol)
    XCTAssertEqual(error.error.thriftErrorCode, code.thriftErrorCode, file: file, line: line)
    XCTAssertFalse(error.message?.isEmpty ?? true, file: file, line: line)
  }

  func testAnswersAMessageOfAnotherType() throws {
    try assertAnswer(to: "message", type: .reply, is: .invalidMessageType)
    try assertAnswer(to: "message", type: .exception, is: .invalidMessageType)
  }

  func testAnswersACallWithoutAServiceName() throws {
    try assertAnswer(to: "message", type: .call, is: .invalidProtocol)
  }

  func testAnswersACallForAnUnknownService() throws {
    try assertAnswer(to: "Calculator:message", type: .call, is: .internalError)
  }

  func testAnswersNoOneWayCall() throws {
    for name in ["message", "Calculator:message"] {
      transport.reset()
      try proto.writeMessageBegin(name: name, type: .oneway, sequenceID: 7)
      try proto.writeFieldStop()
      try transport.flush()
      let output = TMemoryBufferTransport()
      try sut.process(on: proto, outProtocol: TBinaryProtocol(on: output))
      XCTAssertTrue(output.writeBuffer.isEmpty)
    }
  }

  func testUsesDefaultProcessorForNonMultiplexedMessage() throws {
    let calculator = Calculator()
    let calculatorProcessor = CalculatorProcessor(service: calculator)
    sut.register(defaultProcessor: calculatorProcessor)
    try proto.writeMessageBegin(name: "message", type: .call, sequenceID: 1)
    try transport.flush()
    try sut.process(on: proto, outProtocol: proto)
    XCTAssertTrue(calculatorProcessor.processCalled)
  }

  func testProcessorsReadTheHeaderOfTheirMessage() throws {
    let processor = HeaderProcessor()
    sut.register(defaultProcessor: processor)
    sut.register(processor: processor, for: "Calculator")
    for name in ["message", "Calculator:message"] {
      transport.reset()
      try proto.writeMessageBegin(name: name, type: .oneway, sequenceID: 7)
      try transport.flush()
      try sut.process(on: proto, outProtocol: proto)
      XCTAssertEqual(processor.header?.name, "message")
      XCTAssertEqual(processor.header?.type, .oneway)
      XCTAssertEqual(processor.header?.sequenceID, 7)
      processor.header = nil
    }
  }

  func testUsesProcessorForMultiplexedMessage() throws {
    let calculator = Calculator()
    let calculatorProcessor = CalculatorProcessor(service: calculator)
    sut.register(processor: calculatorProcessor, for: "Calculator")
    try proto.writeMessageBegin(name: "Calculator:message", type: .call, sequenceID: 1)
    try transport.flush()
    try sut.process(on: proto, outProtocol: proto)
    XCTAssertTrue(calculatorProcessor.processCalled)
  }

  func testCallMessageDoesNotThrowError() throws {
    let calculator = Calculator()
    let calculatorProcessor = CalculatorProcessor(service: calculator)
    sut.register(defaultProcessor: calculatorProcessor)
    try proto.writeMessageBegin(name: "message", type: .call, sequenceID: 1)
    try transport.flush()
    try sut.process(on: proto, outProtocol: proto)
  }

  func testOneWayMessageDoesNotThrowError() throws {
    let calculator = Calculator()
    let calculatorProcessor = CalculatorProcessor(service: calculator)
    sut.register(defaultProcessor: calculatorProcessor)
    try proto.writeMessageBegin(name: "message", type: .oneway, sequenceID: 1)
    try transport.flush()
    try sut.process(on: proto, outProtocol: proto)
  }

}
