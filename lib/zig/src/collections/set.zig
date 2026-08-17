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
const protocol = @import("../protocol/protocol.zig");
const utils = @import("utils.zig");
const internal = @import("../internal/mod.zig");

const Allocator = std.mem.Allocator;
const containsDeinit = utils.containsDeinit;

pub fn Set(comptime T: type) type {
    return struct {
        // Internal const to identify struct as a thrift Set
        pub const __IsSet = true;

        const Context = utils.Context(T);
        const BackingMap = std.hash_map.HashMap(T, void, Context, std.hash_map.default_max_load_percentage);
        const Iterator = struct {
            inner: BackingMap.Iterator,

            pub fn init(map: *const BackingMap) @This() {
                return .{
                    .inner = map.iterator(),
                };
            }

            pub fn next(self: *@This()) ?*T {
                if (self.inner.next()) |n| {
                    return n.key_ptr;
                }
                return null;
            }
        };

        allocator: std.mem.Allocator,
        map: BackingMap,

        pub fn init(allocator: std.mem.Allocator) @This() {
            return .{
                .allocator = allocator,
                .map = .init(allocator),
            };
        }

        pub fn deinit(self: *@This()) void {
            if (comptime containsDeinit(T)) {
                var iter = self.map.iterator();
                while (iter.next()) |entry| {
                    entry.key_ptr.deinit();
                }
            }
            self.map.deinit();
        }

        pub fn put(self: *@This(), value: T) !void {
            const shouldDeinit = comptime containsDeinit(T);

            const gop = try self.map.getOrPut(value);
            if (gop.found_existing) {
                if (shouldDeinit) {
                    var duplicate = value;
                    duplicate.deinit();
                }
            }
        }

        pub fn iterator(self: *const @This()) Iterator {
            return .init(&self.map);
        }

        pub fn count(self: *const @This()) usize {
            return self.map.count();
        }

        pub fn contains(self: *const @This(), key: T) bool {
            return self.map.contains(key);
        }

        // The error sets here are explicit because Zig cannot infer them for a type that contains
        // itself through a container.
        pub fn clone(self: @This(), allocator: Allocator) Allocator.Error!@This() {
            var c: @This() = .init(allocator);
            errdefer c.deinit();

            var iter = self.map.iterator();
            while (iter.next()) |pair| {
                var item = try utils.cloneVar(T, allocator, pair.key_ptr.*);
                errdefer utils.deinitVar(T, &item);
                try c.put(item);
            }

            return c;
        }

        pub fn eql(self: @This(), other: @This()) bool {
            if (self.count() != other.count()) {
                return false;
            }

            var it = self.iterator();
            while (it.next()) |entry| {
                if (!other.contains(entry.*)) {
                    return false;
                }
            }

            return true;
        }

        /// Equal sets can hold their elements in a different order, so the order must not matter.
        pub fn hash(self: *const @This(), hasher: anytype) void {
            var sum: u64 = 0;
            var it = self.iterator();
            while (it.next()) |item| {
                sum +%= (Context{}).hash(item.*);
            }
            internal.hash(hasher, self.count());
            internal.hash(hasher, sum);
        }

        pub fn format(self: *const @This(), writer: *std.Io.Writer) std.Io.Writer.Error!void {
            try writer.print("Set({s}){{", .{@typeName(T)});
            var it = self.iterator();
            const c = self.count();
            var i: usize = 1;
            while (it.next()) |item| : (i += 1) {
                try internal.format(writer, item.*);
                if (i < c) {
                    try writer.print(", ", .{});
                }
            }
            try writer.print("}}", .{});
        }

        pub fn writeToProtocol(self: *const @This(), oProt: *protocol.TProtocol) anyerror!void {
            const valTType = protocol.typeToTType(T);
            try oProt.writeSetBegin(.{ .eType = valTType, .size = @intCast(self.map.count()) });
            var iter = self.map.iterator();
            while (iter.next()) |pair| {
                try protocol.writeToProtocol(T, pair.key_ptr.*, oProt);
            }
            try oProt.writeSetEnd();
        }

        pub fn readFromProtocol(allocator: Allocator, prot: *protocol.TProtocol) anyerror!@This() {
            const setIdent = try prot.readSetBegin();
            // The element type of an empty set has no meaning, and peers may send any.
            if (setIdent.size > 0) {
                try protocol.validateWireType(protocol.typeToTType(T), setIdent.eType);
            }
            var val: @This() = .init(allocator);
            errdefer val.deinit();
            for (0..@intCast(setIdent.size)) |_| {
                var item = try protocol.readFromProtocol(T, allocator, prot);
                errdefer utils.deinitVar(T, &item);
                try val.put(item);
            }
            try prot.readSetEnd();
            return val;
        }
    };
}
