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

const std = @import("std");
const thrift = @import("thrift");
const thrift_test = @import("thrift_test");

const t = std.testing;
const TTestingMemoryTransport = thrift.transport.TTestingMemoryTransport;

const Call = @typeInfo(@TypeOf(thrift_test.TSecondServiceClient.secondtestString)).@"fn".return_type.?;

/// Calls secondtestString for the service "Missing", with replies that were written in advance.
fn callMissingService(comptime Protocol: type, replies: *TTestingMemoryTransport, requests: *TTestingMemoryTransport) Call {
    const config: thrift.TConfiguration = .default;
    var replies_itf = replies.interface();
    var requests_itf = requests.interface();

    var in_inst: Protocol = try .init(t.allocator, &replies_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();

    var out_inst: Protocol = try .init(t.allocator, &requests_itf, &config);
    var out_mux: thrift.TMultiplexedProtocol = try .init(t.allocator, out_inst.interface(), "Missing");
    defer out_mux.deinit();
    var out = out_mux.interface();

    var client = thrift_test.TSecondServiceClient.init(t.allocator, &in, &out);
    return client.secondtestString(.initFromBorrowed("arg"));
}

fn expectUnknownServiceReported(comptime Protocol: type) !void {
    const config: thrift.TConfiguration = .default;
    var requests: TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer requests.deinit();
    var replies: TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer replies.deinit();

    // The first call only produces the request, since there is no reply yet.
    try t.expectError(error.EndOfStream, callMissingService(Protocol, &replies, &requests));

    {
        var requests_itf = requests.interface();
        var replies_itf = replies.interface();
        var in_inst: Protocol = try .init(t.allocator, &requests_itf, &config);
        defer in_inst.deinit();
        var in = in_inst.interface();
        var out_inst: Protocol = try .init(t.allocator, &replies_itf, &config);
        defer out_inst.deinit();
        var out = out_inst.interface();

        var mux: thrift.TMultiplexedProcessor = .init(t.allocator);
        defer mux.deinit();
        try mux.process(&in, &out);
    }

    var unused: TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer unused.deinit();
    var result = try callMissingService(Protocol, &replies, &unused);
    defer result.deinit();
    try t.expectEqualStrings("Unknown service: Missing", result.err.TApplicationException.message.contents);
    // The next reply starts right after this one.
    try replies.expectFullyConsumed();
}

test "client reports the exception for a service that the server does not know" {
    try expectUnknownServiceReported(thrift.TBinaryProtocol);
    try expectUnknownServiceReported(thrift.TCompactProtocol);
}
