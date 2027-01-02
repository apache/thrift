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
const internal = @import("../internal/mod.zig");
const utils = @import("../collections/utils.zig");
const protocol = @import("../protocol/protocol.zig");

const Allocator = std.mem.Allocator;

/// Owns a value of any Thrift type on the heap. The compiler generates it for fields that the IDL
/// marks with `&`, which is what allows a struct, union or exception to contain itself.
pub fn Box(comptime T: type) type {
    return struct {
        allocator: Allocator,
        value: *T,

        /// Takes ownership of `value`, also when this fails.
        pub fn init(allocator: Allocator, value: T) Allocator.Error!@This() {
            const ptr = allocator.create(T) catch |err| {
                var owned = value;
                utils.deinitVar(T, &owned);
                return err;
            };
            ptr.* = value;
            return .{ .allocator = allocator, .value = ptr };
        }

        // The error sets here are explicit because Zig cannot infer them for recursive types.

        /// Only for types that have an `initDefault` themselves, such as generated structs.
        pub fn initDefault(allocator: Allocator) Allocator.Error!@This() {
            return .init(allocator, try T.initDefault(allocator));
        }

        pub fn deinit(self: *@This()) void {
            utils.deinitVar(T, self.value);
            self.allocator.destroy(self.value);
        }

        pub fn clone(self: @This(), allocator: Allocator) Allocator.Error!@This() {
            return .init(allocator, try utils.cloneVar(T, allocator, self.value.*));
        }

        /// Compares the values, not the pointers.
        pub fn eql(self: @This(), other: @This()) bool {
            return utils.equals(T, self.value.*, other.value.*);
        }

        pub fn hash(self: *const @This(), hasher: anytype) void {
            internal.hash(hasher, self.value.*);
        }

        pub fn format(self: *const @This(), writer: *std.Io.Writer) std.Io.Writer.Error!void {
            try internal.format(writer, self.value.*);
        }

        pub fn writeToProtocol(self: *const @This(), prot: *protocol.TProtocol) anyerror!void {
            try protocol.writeToProtocol(T, self.value.*, prot);
        }

        pub fn readFromProtocol(allocator: Allocator, prot: *protocol.TProtocol) anyerror!@This() {
            return .init(allocator, try protocol.readFromProtocol(T, allocator, prot));
        }
    };
}
