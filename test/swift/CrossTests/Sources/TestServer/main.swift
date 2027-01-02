// Licensed to the Apache Software Foundation (ASF) under one
// or more contributor license agreements. See the NOTICE file
// distributed with this work for additional information
// regarding copyright ownership. The ASF licenses this file
// to you under the Apache License, Version 2.0 (the
// "License"); you may not use this file except in compliance
// with the License. You may obtain a copy of the License at
//
//   http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing,
// software distributed under the License is distributed on an
// "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
// KIND, either express or implied. See the License for the
// specific language governing permissions and limitations
// under the License.

import Foundation
import Thrift
import Common

class TestServer {
  var server: Any?

  func run() throws {
    let parameters = try TestServerParameters(arguments: CommandLine.arguments)

    if parameters.showHelp {
      parameters.printHelp()
      return
    }

    let processor = ThriftTestProcessor(service: ThriftTestImpl())
    guard parameters.multiplex else {
      return try serve(processor, parameters)
    }
    // A client that does not multiplex gets the default processor.
    let multiplexed = MultiplexedProcessor(defaultProcessor: processor)
    multiplexed.register(processor: processor, for: "ThriftTest")
    multiplexed.register(processor: SecondServiceProcessor(service: SecondServiceImpl()),
                         for: "SecondService")
    try serve(multiplexed, parameters)
  }

  private func serve<Processor: TProcessor>(_ processor: Processor,
                                            _ parameters: TestServerParameters) throws {
    switch parameters.proto {
    case .binary:
      try serve(processor, TBinaryProtocol.self, parameters)
    case .compact:
      try serve(processor, TCompactProtocol.self, parameters)
    case .json:
      try serve(processor, TJSONProtocol.self, parameters)
    default:
      throw ParserError.unsupportedOption
    }
  }

  private func serve<Processor: TProcessor, P: TProtocol>(
    _ processor: Processor, _ proto: P.Type, _ parameters: TestServerParameters
  ) throws {
    switch (parameters.transport, parameters.domainSocket) {
    case (.buffered, .none):
      server = try TSocketServer(port: parameters.port!, inProtocol: proto, outProtocol: proto, processor: processor)
    case (.framed, .none):
      server = try TFramedSocketServer(port: parameters.port!, inProtocol: proto, outProtocol: proto, processor: processor)
    case (.buffered, .some(let domainSocket)):
      server = try TSocketServer(path: domainSocket, inProtocol: proto, outProtocol: proto, processor: processor)
    case (.framed, .some(let domainSocket)):
      server = try TFramedSocketServer(path: domainSocket, inProtocol: proto, outProtocol: proto, processor: processor)
    default:
      throw ParserError.unsupportedOption
    }
  }
}

let server = TestServer()
try server.run()

RunLoop.main.run()
