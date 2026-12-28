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
import Thrift

/// The transport of a client whose server is a processor in the same process:
/// flush() runs the processor on the request, and the client reads what the
/// processor wrote.
final class ProcessorTransport: TTransport {
  private let processor: TProcessor
  private var request = Data()
  private var unread = Data()

  /// What the processor wrote for the last request.
  private(set) var lastReply = Data()

  init(processor: TProcessor) {
    self.processor = processor
  }

  func read(size: Int) throws -> Data {
    let chunk = Data(unread.prefix(size))
    unread = Data(unread.dropFirst(size))
    return chunk
  }

  func write(data: Data) throws {
    request.append(data)
  }

  func flush() throws {
    let input = TMemoryBufferTransport(readBuffer: request)
    let output = TMemoryBufferTransport()
    request = Data()
    try processor.process(on: TBinaryProtocol(on: input),
                          outProtocol: TBinaryProtocol(on: output))
    lastReply = output.writeBuffer
    unread.append(lastReply)
  }
}
