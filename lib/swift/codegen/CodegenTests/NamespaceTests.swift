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

import Codegen_Shop
import Feed
import Foundation
import Thrift
import Tweet
import user
import XCTest

private final class Handler: Codegen_Shop.Timeline {
  func count() throws -> Int32 { return 3 }
  func newest(place: Location) throws -> Order {
    return Order(place: place, announcement: Tweet(text: "new", place: place),
                 account: Account(number: 1))
  }
  func factory(protocol: Codegen_Shop.`Protocol`) throws -> Factory {
    return Factory(town: `protocol` == .tcp ? "Tcp" : "Http")
  }
}

/// IDL files that are one Swift module together, or that need the names of others.
final class NamespaceTests: XCTestCase {
  func testFilesWithTheSameNamespaceAreOneModule() {
    XCTAssertEqual(Codegen_Shop.Item(name: "sample"), Codegen_Shop.SAMPLE)
    XCTAssertEqual(Order.thriftDefault.item, SAMPLE)
    XCTAssertEqual(Order.thriftDefault.size, Codegen_Shop.Size.small)
  }

  func testClientOfAServiceWithTheNameOfItsParent() throws {
    let processor = Codegen_Shop.TimelineProcessor(service: Handler())
    let transport = ProcessorTransport(processor: processor)
    let client = Codegen_Shop.TimelineClient(inoutProtocol: TBinaryProtocol(on: transport))
    let parent: Feed.TimelineClient = client
    XCTAssertEqual(try parent.count(), 3)
    let place = Location(x: 1, y: 2)
    XCTAssertEqual(try client.newest(place: place).announcement, Tweet(text: "new", place: place))
    XCTAssertEqual(try client.factory(protocol: .tcp).town, "Tcp")
  }
}
