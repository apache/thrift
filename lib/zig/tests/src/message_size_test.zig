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

const t = std.testing;

/// Like a socket, does not know how many bytes the peer still sends.
const Fixture = struct {
    memory: thrift.transport.TTestingMemoryTransport,
    itf: thrift.TTransport = undefined,

    fn unknownRemaining(_: *anyopaque) anyerror!?u64 {
        return null;
    }

    fn init(self: *Fixture) !void {
        self.* = .{ .memory = try .init(t.allocator, t.io) };
        self.itf = self.memory.interface();
        self.itf.remainingReadBytesFn = unknownRemaining;
    }
};

const count = 20;
const text: [90]u8 = @splat('x');

fn writeStrings(out: *thrift.TProtocol) !void {
    try out.writeStructBegin(.{ .allocator = undefined, .name = "" });
    for (0..count) |_| {
        try out.writeFieldBegin(.{ .allocator = undefined, .name = "", .fieldType = .String, .id = 1 });
        try out.writeString(.initFromBorrowed(&text));
        try out.writeFieldEnd();
    }
    try out.writeFieldStop();
    try out.writeStructEnd();
}

fn writeMessage(out: *thrift.TProtocol) !void {
    try out.writeMessageBegin(.{ .allocator = undefined, .name = "f", .msgType = .Call, .sequenceNumber = 1 });
    try writeStrings(out);
    try out.writeMessageEnd();
    try out.flush();
}

fn readStrings(in: *thrift.TProtocol, skip: bool) !void {
    if (skip) return in.skip(t.allocator, .Struct);
    var ident = try in.readStructBegin(t.allocator);
    defer ident.deinit();
    while (true) {
        var field = try in.readFieldBegin(t.allocator);
        defer field.deinit();
        if (field.fieldType == .Stop) break;
        var value = try in.readString(t.allocator);
        value.deinit();
        try in.readFieldEnd();
    }
    try in.readStructEnd();
}

fn readMessage(in: *thrift.TProtocol, skip: bool) !void {
    var ident = try in.readMessageBegin(t.allocator);
    defer ident.deinit();
    try readStrings(in, skip);
    try in.readMessageEnd();
}

fn expectLimit(comptime Protocol: type) !void {
    const default: thrift.TConfiguration = .default;
    for ([_]bool{ false, true }) |skip| {
        var fixture: Fixture = undefined;
        try fixture.init();
        defer fixture.memory.deinit();
        var out_inst: Protocol = try .init(t.allocator, &fixture.itf, &default);
        defer out_inst.deinit();
        var out = out_inst.interface();
        try writeMessage(&out);
        const size: i32 = @intCast(fixture.memory.buffer.written().len);
        try writeMessage(&out);
        try writeMessage(&out);

        // Each message may use the whole limit.
        const exact: thrift.TConfiguration = .{ .maxMessageSize = size };
        var in_inst: Protocol = try .init(t.allocator, &fixture.itf, &exact);
        defer in_inst.deinit();
        var in = in_inst.interface();
        try readMessage(&in, skip);
        try readMessage(&in, skip);

        // Every string is far below the limit, but the message is one byte above it.
        const tight: thrift.TConfiguration = .{ .maxMessageSize = size - 1 };
        var tight_inst: Protocol = try .init(t.allocator, &fixture.itf, &tight);
        defer tight_inst.deinit();
        var tight_in = tight_inst.interface();
        try t.expectError(error.SizeLimitExceeded, readMessage(&tight_in, skip));
    }
}

test "maxMessageSize limits all values of a binary message together" {
    try expectLimit(thrift.TBinaryProtocol);
}

test "maxMessageSize limits all values of a compact message together" {
    try expectLimit(thrift.TCompactProtocol);
}

fn expectStructLimit(comptime Protocol: type) !void {
    const default: thrift.TConfiguration = .default;
    var fixture: Fixture = undefined;
    try fixture.init();
    defer fixture.memory.deinit();
    var out_inst: Protocol = try .init(t.allocator, &fixture.itf, &default);
    defer out_inst.deinit();
    var out = out_inst.interface();
    try writeStrings(&out);
    const size: i32 = @intCast(fixture.memory.buffer.written().len);
    try writeStrings(&out);
    try writeStrings(&out);

    const exact: thrift.TConfiguration = .{ .maxMessageSize = size };
    var in_inst: Protocol = try .init(t.allocator, &fixture.itf, &exact);
    defer in_inst.deinit();
    var in = in_inst.interface();
    try readStrings(&in, false);
    try readStrings(&in, false);

    const tight: thrift.TConfiguration = .{ .maxMessageSize = size - 1 };
    var tight_inst: Protocol = try .init(t.allocator, &fixture.itf, &tight);
    defer tight_inst.deinit();
    var tight_in = tight_inst.interface();
    try t.expectError(error.SizeLimitExceeded, readStrings(&tight_in, false));
}

test "maxMessageSize applies to each struct read without a message" {
    try expectStructLimit(thrift.TBinaryProtocol);
    try expectStructLimit(thrift.TCompactProtocol);
}

fn expectContainerLimit(comptime Protocol: type) !void {
    const default: thrift.TConfiguration = .default;
    for ([_]thrift.protocol.TType{ .List, .Set, .Map }) |container| {
        var fixture: Fixture = undefined;
        try fixture.init();
        defer fixture.memory.deinit();
        var out_inst: Protocol = try .init(t.allocator, &fixture.itf, &default);
        defer out_inst.deinit();
        var out = out_inst.interface();
        try out.writeStructBegin(.{ .allocator = undefined, .name = "" });
        try out.writeFieldBegin(.{ .allocator = undefined, .name = "", .fieldType = .String, .id = 1 });
        try out.writeString(.initFromBorrowed(&text));
        try out.writeFieldEnd();
        try out.writeFieldBegin(.{ .allocator = undefined, .name = "", .fieldType = container, .id = 2 });
        switch (container) {
            .List => try out.writeListBegin(.{ .eType = .Bool, .size = 40 }),
            .Set => try out.writeSetBegin(.{ .eType = .Bool, .size = 40 }),
            else => try out.writeMapBegin(.{ .kType = .Bool, .vType = .Bool, .size = 40 }),
        }

        // The elements alone would fit, but not after the string. They are not even sent, so
        // this has to be noticed before reading them.
        const config: thrift.TConfiguration = .{ .maxMessageSize = 120 };
        var in_inst: Protocol = try .init(t.allocator, &fixture.itf, &config);
        defer in_inst.deinit();
        var in = in_inst.interface();
        try t.expectError(error.SizeLimitExceeded, in.skip(t.allocator, .Struct));
    }
}

test "a container has to fit into what is left of maxMessageSize" {
    try expectContainerLimit(thrift.TBinaryProtocol);
    try expectContainerLimit(thrift.TCompactProtocol);
}
