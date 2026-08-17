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
const cd = @import("container_defaults");

const t = std.testing;

/// Reads a T from a struct that has no fields on the wire.
fn readEmpty(comptime T: type, allocator: std.mem.Allocator) !T {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    try (try transport.writer()).writeByte(0); // field stop
    var transport_itf = transport.interface();
    const config = thrift.TConfiguration.default;
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    return T.readFromProtocol(allocator, &in);
}

fn expectDefaults(value: *const cd.Defaults) !void {
    try t.expectEqualSlices(i32, &.{ 1, 2 }, value.numbers.items());

    try t.expectEqual(2, value.tags.count());
    var tag: thrift.String = try .initFromSlice(t.allocator, "b");
    defer tag.deinit();
    try t.expect(value.tags.contains(tag));

    try t.expectEqual(2, value.by_name.count());
    var name: thrift.String = try .initFromSlice(t.allocator, "two");
    defer name.deinit();
    try t.expectEqual(2, value.by_name.get(name).?);

    try t.expectEqualStrings("x", value.maybe.?.items()[0].contents);
    try t.expectEqualSlices(i32, &.{3}, value.aliased.items());

    try t.expectEqual(2, value.inners.count());
    try t.expectEqualStrings("custom", value.inners.items()[0].text.contents);
    try t.expectEqualStrings("inner", value.inners.items()[1].text.contents);
    try t.expectEqual(5, value.inners.items()[1].number);

    try t.expectEqualSlices(f64, &.{ 1, 2.5 }, value.nested.get(.RED).?.items());
    try t.expectEqual(0, value.nested.get(.BLUE).?.count());

    try t.expectEqualStrings("c", value.choices.items()[0].text.contents);
    try t.expectEqual(6, value.choices.items()[1].number);

    try t.expectEqualSlices(i32, &.{ 7, 8 }, value.from_const.items());
    try t.expectEqual(0, value.empty_list.count());
    try t.expectEqual(0, value.empty_set.count());
    try t.expectEqual(0, value.empty_map.count());
    try t.expectEqual(0, value.without.count());
}

test "container defaults are set by init" {
    var value = try cd.Defaults.init(t.allocator, .{ .without = .init(t.allocator) });
    defer value.deinit();
    try expectDefaults(&value);
}

test "container defaults are set for fields that are not on the wire" {
    var value = try readEmpty(cd.Defaults, t.allocator);
    defer value.deinit();
    try expectDefaults(&value);

    var args = try readEmpty(cd.DefaultsServiceTakeArgs, t.allocator);
    defer args.deinit();
    try t.expectEqualSlices(i32, &.{9}, args.numbers.items());
}

test "container defaults can be replaced" {
    var numbers: thrift.List(i32) = .init(t.allocator);
    try numbers.append(42);
    var value = try cd.Defaults.init(t.allocator, .{ .numbers = numbers, .without = .init(t.allocator) });
    defer value.deinit();
    try t.expectEqualSlices(i32, &.{42}, value.numbers.items());
}

test "an empty container constant" {
    var empty = try cd.EMPTY.const_value(t.allocator);
    defer empty.deinit();
    try t.expectEqual(0, empty.count());
}

fn initNumeric(allocator: std.mem.Allocator) !void {
    var value = try cd.Numeric.init(allocator, .{});
    value.deinit();
}

fn readNumeric(allocator: std.mem.Allocator) !void {
    var value = try readEmpty(cd.Numeric, allocator);
    value.deinit();
}

test "a failed allocation while setting defaults leaks nothing" {
    try t.checkAllAllocationFailures(t.allocator, initNumeric, .{});
    try t.checkAllAllocationFailures(t.allocator, readNumeric, .{});
}
