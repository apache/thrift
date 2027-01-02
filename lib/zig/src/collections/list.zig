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
const utils = @import("utils.zig");
const internal = @import("../internal/mod.zig");
const protocol = @import("../protocol/protocol.zig");

const Allocator = std.mem.Allocator;

/// Upper bound on the memory reserved for a list before any of its elements is read.
const MAX_INITIAL_READ_BYTES = 4096;

pub fn List(comptime T: type) type {
    return struct {
        // Internal const to identify struct as a thrift List
        pub const __IsList = true;

        allocator: Allocator,
        backList: std.ArrayList(T),

        pub fn init(allocator: std.mem.Allocator) @This() {
            return .{
                .allocator = allocator,
                .backList = .empty,
            };
        }

        pub fn initCapacity(allocator: std.mem.Allocator, capacity: usize) !@This() {
            return .{
                .allocator = allocator,
                .backList = try .initCapacity(allocator, capacity),
            };
        }

        pub fn deinit(self: *@This()) void {
            const shouldDeinitVal = comptime utils.containsDeinit(T);
            if (shouldDeinitVal) {
                for (self.backList.items) |*item| {
                    item.deinit();
                }
            }
            self.backList.deinit(self.allocator);
        }

        pub fn append(self: *@This(), value: T) !void {
            try self.backList.append(self.allocator, value);
        }

        pub fn count(self: *const @This()) usize {
            return self.backList.items.len;
        }

        pub fn iterator(self: *@This()) ListIterator(T) {
            return ListIterator(T).init(&self.backList);
        }

        pub fn items(self: *const @This()) []T {
            return self.backList.items;
        }

        // The error sets here are explicit because Zig cannot infer them for a type that contains
        // itself through a container.
        pub fn clone(self: @This(), allocator: Allocator) Allocator.Error!@This() {
            var c: @This() = try initCapacity(allocator, self.backList.items.len);
            errdefer c.deinit();

            for (self.backList.items) |item| {
                c.append(try utils.cloneVar(T, allocator, item)) catch unreachable;
            }

            return c;
        }

        pub fn eql(self: @This(), other: @This()) bool {
            if (self.count() != other.count()) {
                return false;
            }

            for (self.backList.items, 0..) |item, i| {
                if (!utils.equals(T, item, other.items()[i])) {
                    return false;
                }
            }

            return true;
        }

        pub fn hash(self: *const @This(), hasher: anytype) void {
            internal.hash(hasher, self.count());
            for (self.backList.items) |item| {
                internal.hash(hasher, item);
            }
        }

        pub fn format(self: *const @This(), writer: *std.Io.Writer) std.Io.Writer.Error!void {
            try writer.print("List({s}){{", .{@typeName(T)});
            for (self.items(), 1..) |item, i| {
                try internal.format(writer, item);
                if (i < self.items().len) {
                    try writer.print(", ", .{});
                }
            }
            try writer.print("}}", .{});
        }

        pub fn writeToProtocol(self: *const @This(), prot: *protocol.TProtocol) anyerror!void {
            const valTType = protocol.typeToTType(T);
            try prot.writeListBegin(.{ .eType = valTType, .size = @intCast(self.backList.items.len) });
            for (self.backList.items) |*item| {
                try protocol.writeToProtocol(T, item.*, prot);
            }
            try prot.writeListEnd();
        }

        pub fn readFromProtocol(allocator: Allocator, prot: *protocol.TProtocol) anyerror!@This() {
            const listIdent = try prot.readListBegin();
            // The element type of an empty list has no meaning, and peers may send any.
            if (listIdent.size > 0) {
                try protocol.validateWireType(protocol.typeToTType(T), listIdent.eType);
            }
            const size: usize = @intCast(listIdent.size);
            // The size comes from the peer, so only trust it up to a small budget and
            // let the list grow as elements actually arrive.
            const maxInitialCapacity = comptime @max(1, MAX_INITIAL_READ_BYTES / @max(1, @sizeOf(T)));
            var val: @This() = try .initCapacity(allocator, @min(size, maxInitialCapacity));
            errdefer val.deinit();
            for (0..size) |_| {
                var item = try protocol.readFromProtocol(T, allocator, prot);
                errdefer utils.deinitVar(T, &item);
                try val.append(item);
            }
            try prot.readListEnd();
            return val;
        }
    };
}

pub fn ListIterator(comptime T: type) type {
    return struct {
        items: []T,
        index: usize = 0,

        pub fn init(list: *std.ArrayList(T)) @This() {
            return .{
                .items = list.items,
                .index = 0,
            };
        }

        pub fn next(self: *@This()) ?*T {
            if (self.index >= self.items.len) return null;
            const item = &self.items[self.index];
            self.index += 1;
            return item;
        }
    };
}

const testing = std.testing;
const root = @import("../root.zig");
const memory_transport = @import("../testing/memory_transport.zig");

fn unknownRemainingReadBytes(_: *anyopaque) anyerror!?u64 {
    return null;
}

test "readFromProtocol does not allocate for elements that have not arrived" {
    var config = root.TConfiguration.default;
    var transport = try memory_transport.TTestingMemoryTransport.init(testing.allocator, testing.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    // A stream transport such as TSocket cannot tell how much data is left.
    transport_itf.remainingReadBytesFn = unknownRemainingReadBytes;

    var writer_impl = try root.TBinaryProtocol.init(testing.allocator, &transport_itf, &config);
    defer writer_impl.deinit();
    try writer_impl.writeListBegin(.{ .eType = .I64, .size = 10_000_000 });
    try writer_impl.writeI64(1);
    try writer_impl.writeI64(2);
    try transport.flush();

    var reader_impl = try root.TBinaryProtocol.init(testing.allocator, &transport_itf, &config);
    defer reader_impl.deinit();
    var prot = reader_impl.interface();

    var buffer: [64 * 1024]u8 = undefined;
    var fixed = std.heap.FixedBufferAllocator.init(&buffer);
    try testing.expectError(error.EndOfStream, List(i64).readFromProtocol(fixed.allocator(), &prot));
}

fn readStringList(allocator: Allocator, transport: *memory_transport.TTestingMemoryTransport, expected: usize) !void {
    var config = root.TConfiguration.default;
    transport.reader_.seek = 0;
    var transport_itf = transport.interface();
    var protocol_impl = try root.TBinaryProtocol.init(testing.allocator, &transport_itf, &config);
    defer protocol_impl.deinit();
    var prot = protocol_impl.interface();

    var val = try List(root.String).readFromProtocol(allocator, &prot);
    defer val.deinit();
    try testing.expectEqual(expected, val.count());
}

test "readFromProtocol frees everything when growing the list fails" {
    const size = 300; // more than the initial capacity holds
    var config = root.TConfiguration.default;
    var transport = try memory_transport.TTestingMemoryTransport.init(testing.allocator, testing.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    var protocol_impl = try root.TBinaryProtocol.init(testing.allocator, &transport_itf, &config);
    defer protocol_impl.deinit();
    try protocol_impl.writeListBegin(.{ .eType = .String, .size = size });
    for (0..size) |_| {
        try protocol_impl.writeI32(4);
        for ("item") |byte| try protocol_impl.writeByte(byte);
    }
    try transport.flush();

    try testing.checkAllAllocationFailures(testing.allocator, readStringList, .{ &transport, size });
}
