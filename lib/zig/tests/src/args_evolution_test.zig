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
const evolution = @import("args_evolution");

const t = std.testing;

const Handler = struct {
    calls: usize = 0,

    pub fn add(self: *Handler, a: i32, added: i32, label: thrift.String, scale: i32, numbers: thrift.List(i32)) !evolution.EvolvedAddResult {
        self.calls += 1;
        try t.expectEqual(@as(i32, 5), a);
        try t.expectEqual(@as(i32, 0), added);
        try t.expectEqualStrings("", label.contents);
        try t.expectEqual(@as(i32, 7), scale);
        try t.expectEqual(@as(usize, 0), numbers.count());
        return .success(a);
    }

    pub fn strict(self: *Handler, a: i32, b: i32) !evolution.EvolvedStrictResult {
        self.calls += 1;
        return .success(a + b);
    }
};

/// Calls the method the way a client does that only knows about its first parameter.
fn callWithFirstArgument(method: []const u8, stub: *Handler) !void {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();

    var config = thrift.TConfiguration.default;
    var request: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer request.deinit();
    try request.writeMessageBegin(.{ .allocator = undefined, .name = method, .msgType = .Call, .sequenceNumber = 1 });
    try request.writeStructBegin(.{ .allocator = undefined, .name = "" });
    try request.writeFieldBegin(.{ .allocator = undefined, .name = "a", .fieldType = .I32, .id = 1 });
    try request.writeI32(5);
    try request.writeFieldEnd();
    try request.writeFieldStop();
    try request.writeStructEnd();
    try request.writeMessageEnd();
    try request.flush();

    var handler = evolution.EvolvedHandler.init(stub);
    var processor = evolution.EvolvedProcessor{ .allocator = t.allocator, .handler = &handler };
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in_prot = in_inst.interface();
    var out_prot = request.interface();
    try processor.process(&in_prot, &out_prot);
}

test "arguments an older client does not send get their default value" {
    var stub: Handler = .{};
    try callWithFirstArgument("add", &stub);
    try t.expectEqual(@as(usize, 1), stub.calls);
}

test "a missing required argument is still rejected" {
    var stub: Handler = .{};
    try t.expectError(error.InboundReadFailed, callWithFirstArgument("strict", &stub));
    try t.expectEqual(@as(usize, 0), stub.calls);
}
