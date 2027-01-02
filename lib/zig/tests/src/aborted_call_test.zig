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
const oneway = @import("oneway_test");
const thrift_test = @import("thrift_test");

const t = std.testing;

fn expectUnusableAfterAbortedCall(comptime Protocol: type, framed: bool) !void {
    const config: thrift.TConfiguration = .{ .maxMessageSize = 100 };
    var memory: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    var framed_inst: thrift.transport.TFramedTransport = undefined;
    var transport = memory.interface();
    if (framed) {
        framed_inst = try .init(t.allocator, transport, &config);
        transport = framed_inst.interface();
    }
    defer transport.deinit();

    var prot_inst: Protocol = try .init(t.allocator, &transport, &config);
    defer prot_inst.deinit();
    var prot = prot_inst.interface();

    const long: [200]u8 = @splat('x');
    var client = thrift_test.TSecondServiceClient.init(t.allocator, &prot, &prot);
    try t.expectError(error.SizeLimitExceeded, client.secondtestString(.initFromBorrowed(&long)));

    // Another call would follow the unfinished one, and the peer would misread both. That is
    // also true for another client that shares the protocol.
    const written = memory.buffer.written().len;
    try t.expectError(error.UnfinishedMessage, client.secondtestString(.initFromBorrowed("ok")));
    var other = oneway.TOnewayServiceClient.init(t.allocator, &prot, &prot);
    try t.expectError(error.UnfinishedMessage, other.fire(1));
    try t.expectEqual(written, memory.buffer.written().len);
}

test "no call follows one that was not written completely" {
    try expectUnusableAfterAbortedCall(thrift.TBinaryProtocol, false);
    try expectUnusableAfterAbortedCall(thrift.TBinaryProtocol, true);
    try expectUnusableAfterAbortedCall(thrift.TCompactProtocol, false);
    try expectUnusableAfterAbortedCall(thrift.TCompactProtocol, true);
}

fn expectNothingSentOnClose(comptime Protocol: type) !void {
    const config: thrift.TConfiguration = .{ .maxMessageSize = 100 };
    var memory: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    var framed: thrift.transport.TFramedTransport = try .init(t.allocator, memory.interface(), &config);
    var transport = framed.interface();
    defer transport.deinit();

    var prot_inst: Protocol = try .init(t.allocator, &transport, &config);
    defer prot_inst.deinit();
    var prot = prot_inst.interface();

    const long: [200]u8 = @splat('x');
    var client = thrift_test.TSecondServiceClient.init(t.allocator, &prot, &prot);
    try t.expectError(error.SizeLimitExceeded, client.secondtestString(.initFromBorrowed(&long)));
    try transport.close();
    try t.expectEqualStrings("", memory.buffer.written());
}

test "closing a framed transport does not send an unfinished call" {
    try expectNothingSentOnClose(thrift.TBinaryProtocol);
    try expectNothingSentOnClose(thrift.TCompactProtocol);
}
