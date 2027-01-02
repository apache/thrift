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

/**
 `TMultiplexedProcessor` is a `TProcessor` allowing
 a single `TServer` to provide multiple services.

 To do so, you instantiate the processor and then register additional
 processors with it, as shown in the following example:

 let processor = MultiplexedProcessor()

 processor.register(processor: CalculatorProcessor(service: CalculatorService()), for: "Calculator")
 processor.register(processor: WeatherProcessor(service: WeatherService()), for: "Weather")

 let server = try TSocketServer(port: 9090,
                                inProtocol: TCompactProtocol.self,
                                outProtocol: TCompactProtocol.self,
                                processor: processor)

 */
public class MultiplexedProcessor: TProcessor {

  private var processors = [String: TProcessor]()
  private var defaultProcessor: TProcessor?

  public init(defaultProcessor: TProcessor? = nil) {
    self.defaultProcessor = defaultProcessor
  }

  public func register(defaultProcessor processor: TProcessor) {
    defaultProcessor = processor
  }

  public func register(processor: TProcessor, for service: String) {
    processors[service] = processor
  }

  public func process(on inProtocol: TProtocol, outProtocol: TProtocol) throws {
    let message = try inProtocol.readMessageBegin()
    let (name, type, sequenceID) = message
    let error: TApplicationError

    if type != .call && type != .oneway {
      error = TApplicationError(error: .invalidMessageType,
                                message: "Invalid message type for function \(name)")
    } else if let separatorIndex = name.firstIndex(of: Character(.multiplexSeparator)) {
      let serviceName = String(name.prefix(upTo: separatorIndex))
      let messageName = String(name.suffix(from: name.index(after: separatorIndex)))
      if let processor = processors[serviceName] {
        let storedMessage = StoredMessage(message: (messageName, type, sequenceID),
                                          proto: inProtocol)
        return try processor.process(on: storedMessage, outProtocol: outProtocol)
      }
      error = TApplicationError(error: .internalError,
                                message: "Service name not found: \(serviceName)")
    } else if let processor = defaultProcessor {
      return try processor.process(on: StoredMessage(message: message, proto: inProtocol),
                                   outProtocol: outProtocol)
    } else {
      error = TApplicationError(error: .invalidProtocol,
                                message: "Service name not found in message name: \(name)")
    }

    // No processor can take the call. Answer it and go on with the next one.
    try inProtocol.skip(type: .struct)
    try inProtocol.readMessageEnd()
    if type != .oneway {
      try outProtocol.writeException(messageName: name, sequenceID: sequenceID, ex: error)
      try outProtocol.transport.flush()
    }
  }
}

/// The rest of a message whose header has been read. A processor that gets it reads
/// the header again.
private final class StoredMessage: TProtocolDecorator {

  private let message: (String, TMessageType, Int32)

  init(message: (String, TMessageType, Int32), proto: TProtocol) {
    self.message = message
    super.init(proto: proto)
  }

  required init(on transport: TTransport) {
    fatalError("init(on:) has not been implemented")
  }

  override func readMessageBegin() throws -> (String, TMessageType, Int32) {
    return message
  }
}
