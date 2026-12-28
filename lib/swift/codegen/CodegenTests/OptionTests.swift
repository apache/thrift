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

import CodegenTest
import Codegen_Base
import Foundation
import Thrift
import XCTest

/// Calls the processor when the client flushes the request, unless a step fails.
private final class AsyncTransport: TAsyncTransport {
  enum Step { case write, flush }

  private let transport: ProcessorTransport
  private let failingStep: Step?

  init(processor: TProcessor, failingStep: Step?) {
    transport = ProcessorTransport(processor: processor)
    self.failingStep = failingStep
  }

  func read(size: Int) throws -> Data { return try transport.read(size: size) }

  func write(data: Data) throws {
    if failingStep == .write {
      throw TTransportError(error: .notOpen)
    }
    try transport.write(data: data)
  }

  func flush() throws {
    if failingStep == .flush {
      throw TTransportError(error: .notOpen)
    }
    try transport.flush()
  }

  func flush(_ completion: @escaping (TAsyncTransport, Error?) -> ()) {
    do {
      try flush()
      completion(self, nil)
    } catch {
      completion(self, error)
    }
  }
}

private struct AsyncTransportFactory: TAsyncTransportFactory {
  let processor: TProcessor
  var failingStep: AsyncTransport.Step?

  func newTransport() -> AsyncTransport {
    return AsyncTransport(processor: processor, failingStep: failingStep)
  }
}

private final class Handler: ExtendedService {
  var texts: [String] = []

  func inherited(number: Int32) throws -> Int32 {
    if number < 0 {
      throw BaseError(reason: "negative")
    }
    return number + 1
  }

  func inheritedOneway(text: String) throws { texts.append(text) }
  func middle(text: String) throws -> String { return text.uppercased() }
  func own() throws -> Int32 { return Int32(texts.count) }
}

/// Code generated with the options namespaced, async_clients, debug_descriptions
/// and safe_enums.
final class OptionTests: XCTestCase {
  private typealias Client = ExtendedServiceAsyncClient<TBinaryProtocol, AsyncTransportFactory>

  func testAsyncClient() throws {
    let handler = Handler()
    let factory = AsyncTransportFactory(processor: ExtendedServiceProcessor(service: handler))
    // Functions of extended services are part of the protocol, as in the synchronous one.
    let client: ExtendedServiceAsync = Client(with: TBinaryProtocol.self, factory: factory)
    var results: [String] = []

    client.inherited(number: 1) { results.append("\((try? $0.get()) ?? 0)") }
    client.inherited(number: -1) { result in
      if case .failure(let error) = result {
        results.append((error as? BaseError)?.reason ?? "\(error)")
      }
    }
    client.inheritedOneway(text: "hello") { results.append((try? $0.get()) == nil ? "error" : "") }
    client.middle(text: "abc") { results.append((try? $0.get()) ?? "error") }
    client.own { results.append("\((try? $0.get()) ?? 0)") }

    XCTAssertEqual(results, ["2", "negative", "", "ABC", "1"])
    XCTAssertEqual(handler.texts, ["hello"])
  }

  func testAsyncClientReportsAnErrorOnce() throws {
    let processor = ExtendedServiceProcessor(service: Handler())
    for step in [AsyncTransport.Step.write, .flush] {
      let factory = AsyncTransportFactory(processor: processor, failingStep: step)
      let client = Client(with: TBinaryProtocol.self, factory: factory)
      var results: [String] = []

      client.own { results.append((try? $0.get()) == nil ? "error" : "success") }
      client.inheritedOneway(text: "") {
        results.append((try? $0.get()) == nil ? "error" : "success")
      }

      XCTAssertEqual(results, ["error", "error"], "\(step)")
    }
  }

  func testDefaultValuesOfTypesThatTheModuleDoesNotImport() {
    let defaults = SharedDefaults()
    XCTAssertEqual(defaults.tone.rawValue, 2)
    XCTAssertEqual(defaults.settings.origin.x, 1)
    XCTAssertEqual(defaults.settings.tone.rawValue, 1)
    XCTAssertEqual(defaults.settings.others.map { $0.x }, [2])
  }

  func testDebugDescriptions() {
    XCTAssertEqual(BasePoint(x: 1, color: .red).debugDescription, "BasePoint(x=1, color=red)")
    XCTAssertEqual(String(reflecting: Value.number(val: 1)), "Value.number(val: 1)")
  }

  func testSafeEnums() throws {
    XCTAssertEqual(BaseColor(rawValue: 99)?.rawValue, 99)
    XCTAssertEqual(Status(rawValue: 0), .unknown)
    XCTAssertEqual(Status(rawValue: 1), .ready)
    XCTAssertEqual(Status(rawValue: 5)?.rawValue, 5)
    XCTAssertNotEqual(Status(rawValue: 5), .unknown)
  }
}
