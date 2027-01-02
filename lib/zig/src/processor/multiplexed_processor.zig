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
const protocol = @import("../protocol/mod.zig");
const stored_protocol = @import("../protocol/stored_protocol.zig");
const application_exception = @import("../lib/application_exception.zig");
const types = @import("../lib/types.zig");

const Allocator = std.mem.Allocator;
const testing = std.testing;

const TProtocol = protocol.TProtocol;
const TMessageType = protocol.TMessageType;
const TMessageIdentifier = protocol.TMessageIdentifier;
const TProcessor = @import("processor.zig").TProcessor;
const TStoredProtocol = stored_protocol.TStoredProtocol;
const TApplicationException = application_exception.TApplicationException;
const TApplicationExcpetionType = application_exception.TApplicationExcpetionType;

pub const MultiplexedProcessorError = error{
    DuplicateService,
    InvalidMessageName,
};

pub const SplitName = union(enum) {
    multiplexed: struct { service: []const u8, method: []const u8 },
    plain: []const u8,
};

/// Split a Thrift message name into service + method, or plain method.
/// More than one ':' is invalid
pub fn splitMultiplexName(name: []const u8) MultiplexedProcessorError!SplitName {
    if (std.mem.indexOfScalar(u8, name, ':')) |first| {
        const rest = name[first + 1 ..];
        if (std.mem.indexOfScalar(u8, rest, ':') != null) {
            return MultiplexedProcessorError.InvalidMessageName;
        }
        return .{ .multiplexed = .{
            .service = name[0..first],
            .method = rest,
        } };
    }
    return .{ .plain = name };
}

pub const TMultiplexedProcessor = struct {
    const Self = @This();

    allocator: Allocator,
    processors: std.StringHashMap(TProcessor),
    defaultProcessor: ?TProcessor = null,

    pub fn init(allocator: Allocator) Self {
        return .{
            .allocator = allocator,
            .processors = std.StringHashMap(TProcessor).init(allocator),
        };
    }

    pub fn deinit(self: *Self) void {
        var names = self.processors.keyIterator();
        while (names.next()) |name| self.allocator.free(name.*);
        self.processors.deinit();
    }

    pub fn destroy(self: *Self, a: Allocator) void {
        a.destroy(self);
    }

    pub fn registerDefault(self: *Self, processor: TProcessor) void {
        self.defaultProcessor = processor;
    }

    /// Copies `serviceName`, so it does not have to outlive this call.
    pub fn register(self: *Self, serviceName: []const u8, processor: TProcessor) !void {
        if (self.processors.contains(serviceName)) return MultiplexedProcessorError.DuplicateService;
        const name = try self.allocator.dupe(u8, serviceName);
        errdefer self.allocator.free(name);
        try self.processors.put(name, processor);
    }

    pub fn interface(self: *Self) TProcessor {
        return TProcessor.init(self);
    }

    pub fn process(self: *Self, in: *TProtocol, out: *TProtocol) !void {
        var msg = try in.readMessageBegin(self.allocator);
        defer msg.deinit();

        if (msg.msgType != .Call and msg.msgType != .OneWay) {
            return writeProtocolError(self.allocator, in, out, msg, "Unexpected message type");
        }

        const split = splitMultiplexName(msg.name) catch {
            return writeProtocolError(self.allocator, in, out, msg, "Invalid message name");
        };

        const methodName: []const u8 = switch (split) {
            .multiplexed => |parts| parts.method,
            .plain => |name| name,
        };

        const proc: ?*TProcessor = switch (split) {
            .multiplexed => |parts| self.processors.getPtr(parts.service),
            .plain => if (self.defaultProcessor) |*def| def else null,
        };

        const procPtr = proc orelse {
            switch (split) {
                .multiplexed => |parts| {
                    const errMsg = try std.fmt.allocPrint(
                        self.allocator,
                        "Unknown service: {s}",
                        .{parts.service},
                    );
                    defer self.allocator.free(errMsg);
                    return writeProtocolError(self.allocator, in, out, msg, errMsg);
                },
                .plain => return writeProtocolError(
                    self.allocator,
                    in,
                    out,
                    msg,
                    "No default service setup",
                ),
            }
        };

        const storedMsg = TMessageIdentifier{
            .allocator = self.allocator,
            .name = methodName,
            .msgType = msg.msgType,
            .sequenceNumber = msg.sequenceNumber,
        };

        var stored = try TStoredProtocol.init(self.allocator, in.*, storedMsg);
        defer stored.deinit();

        var storedIntf = stored.interface();
        var localProc = @constCast(procPtr).*;
        return localProc.process(&storedIntf, out);
    }

    fn writeProtocolError(
        allocator: Allocator,
        in: *TProtocol,
        out: *TProtocol,
        msg: TMessageIdentifier,
        message: []const u8,
    ) !void {
        try in.skip(allocator, .Struct);
        try in.readMessageEnd();

        if (msg.msgType == .OneWay) {
            std.log.warn("oneway '{s}' failed: {s}", .{ msg.name, message });
            return;
        }

        var exception = try TApplicationException.init(allocator, .{
            .message = try types.String.initFromSlice(allocator, message),
            .type = @backingInt(TApplicationExcpetionType.ProtocolError),
        });
        defer exception.deinit();

        const ident = TMessageIdentifier{
            .allocator = undefined,
            .name = msg.name,
            .msgType = .Exception,
            .sequenceNumber = msg.sequenceNumber,
        };
        try out.writeMessageBegin(ident);
        try exception.writeToProtocol(out);
        try out.writeMessageEnd();
        try out.flush();
    }
};

test "splitMultiplexName" {
    const m = try splitMultiplexName("ThriftTest:testString");
    try testing.expect(m == .multiplexed);
    try testing.expectEqualStrings("ThriftTest", m.multiplexed.service);
    try testing.expectEqualStrings("testString", m.multiplexed.method);

    const p = try splitMultiplexName("testString");
    try testing.expect(p == .plain);
    try testing.expectEqualStrings("testString", p.plain);

    try testing.expectError(MultiplexedProcessorError.InvalidMessageName, splitMultiplexName("a:b:c"));
}

fn writeEmptyCall(
    prot: *protocol.TBinaryProtocol,
    name: []const u8,
    msgType: TMessageType,
    sequenceNumber: i32,
) !void {
    try prot.writeMessageBegin(.{
        .allocator = undefined,
        .name = name,
        .msgType = msgType,
        .sequenceNumber = sequenceNumber,
    });
    try prot.writeStructBegin(.{
        .allocator = undefined,
        .name = "",
    });
    try prot.writeFieldStop();
    try prot.writeStructEnd();
    try prot.writeMessageEnd();
    try prot.flush();
}

test "multiplexed processor writes exception for unknown Call service" {
    var transport: @import("../testing/memory_transport.zig").TTestingMemoryTransport = try .init(testing.allocator, testing.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    var config = @import("../lib/mod.zig").TConfiguration.default;
    var write_prot: protocol.TBinaryProtocol = try .init(testing.allocator, &transport_itf, &config);
    defer write_prot.deinit();

    try writeEmptyCall(&write_prot, "Missing:ping", .Call, 5);
    const request_len = transport.buffer.written().len;

    var mux = TMultiplexedProcessor.init(testing.allocator);
    defer mux.deinit();

    var read_prot_inst: protocol.TBinaryProtocol = try .init(testing.allocator, &transport_itf, &config);
    defer read_prot_inst.deinit();
    var read_prot = read_prot_inst.interface();
    var out_prot_inst: protocol.TBinaryProtocol = try .init(testing.allocator, &transport_itf, &config);
    defer out_prot_inst.deinit();
    var out_prot = out_prot_inst.interface();

    try mux.process(&read_prot, &out_prot);
    try testing.expect(transport.buffer.written().len > request_len);

    const response_reader = try transport.reader();
    response_reader.seek = request_len;
    var response_ident = try out_prot.readMessageBegin(testing.allocator);
    defer response_ident.deinit();
    try testing.expect(response_ident.msgType == .Exception);
}

test "multiplexed processor writes nothing for unknown OneWay service" {
    var transport: @import("../testing/memory_transport.zig").TTestingMemoryTransport = try .init(testing.allocator, testing.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    var config = @import("../lib/mod.zig").TConfiguration.default;
    var write_prot: protocol.TBinaryProtocol = try .init(testing.allocator, &transport_itf, &config);
    defer write_prot.deinit();

    try writeEmptyCall(&write_prot, "Missing:fire", .OneWay, 6);
    const request_len = transport.buffer.written().len;

    var mux = TMultiplexedProcessor.init(testing.allocator);
    defer mux.deinit();

    var read_prot_inst: protocol.TBinaryProtocol = try .init(testing.allocator, &transport_itf, &config);
    defer read_prot_inst.deinit();
    var read_prot = read_prot_inst.interface();
    var out_prot_inst: protocol.TBinaryProtocol = try .init(testing.allocator, &transport_itf, &config);
    defer out_prot_inst.deinit();
    var out_prot = out_prot_inst.interface();

    try mux.process(&read_prot, &out_prot);
    try testing.expectEqual(request_len, transport.buffer.written().len);
}

test "multiplexed processor writes nothing for invalid OneWay message name" {
    var transport: @import("../testing/memory_transport.zig").TTestingMemoryTransport = try .init(testing.allocator, testing.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    var config = @import("../lib/mod.zig").TConfiguration.default;
    var write_prot: protocol.TBinaryProtocol = try .init(testing.allocator, &transport_itf, &config);
    defer write_prot.deinit();

    try writeEmptyCall(&write_prot, "a:b:c", .OneWay, 8);
    const request_len = transport.buffer.written().len;

    var mux = TMultiplexedProcessor.init(testing.allocator);
    defer mux.deinit();

    var read_prot_inst: protocol.TBinaryProtocol = try .init(testing.allocator, &transport_itf, &config);
    defer read_prot_inst.deinit();
    var read_prot = read_prot_inst.interface();
    var out_prot_inst: protocol.TBinaryProtocol = try .init(testing.allocator, &transport_itf, &config);
    defer out_prot_inst.deinit();
    var out_prot = out_prot_inst.interface();

    try mux.process(&read_prot, &out_prot);
    try testing.expectEqual(request_len, transport.buffer.written().len);
}

const IgnoringProcessor = struct {
    pub fn process(_: *IgnoringProcessor, _: *TProtocol, _: *TProtocol) !void {}
};

test "register copies the service name" {
    var ignoring: IgnoringProcessor = .{};
    var mux = TMultiplexedProcessor.init(testing.allocator);
    defer mux.deinit();

    var buffer: [2]u8 = undefined;
    for (1..4) |i| {
        try mux.register(try std.fmt.bufPrint(&buffer, "s{d}", .{i}), .init(&ignoring));
    }
    buffer = "xx".*;

    try testing.expectEqual(@as(usize, 3), mux.processors.count());
    for ([_][]const u8{ "s1", "s2", "s3" }) |name| try testing.expect(mux.processors.contains(name));
    try testing.expectError(MultiplexedProcessorError.DuplicateService, mux.register("s1", .init(&ignoring)));
}

fn registerServices(allocator: Allocator) !void {
    var ignoring: IgnoringProcessor = .{};
    var mux = TMultiplexedProcessor.init(allocator);
    defer mux.deinit();
    try mux.register("first", .init(&ignoring));
    try mux.register("second", .init(&ignoring));
}

test "register frees everything when it runs out of memory" {
    try testing.checkAllAllocationFailures(testing.allocator, registerServices, .{});
}

test "a heap-allocated processor is cleaned up with deinit and destroy" {
    var ignoring: IgnoringProcessor = .{};
    const mux = try testing.allocator.create(TMultiplexedProcessor);
    mux.* = .init(testing.allocator);
    try mux.register("service", .init(&ignoring));
    mux.deinit();
    mux.destroy(testing.allocator);
}
