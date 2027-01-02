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
const ck = @import("container_keys");

const t = std.testing;

fn hashOf(value: anytype) u64 {
    var hasher = std.hash.Wyhash.init(0);
    value.hash(&hasher);
    return hasher.final();
}

fn text(contents: []const u8) !thrift.String {
    return .initFromSlice(t.allocator, contents);
}

fn list(numbers: []const i32) !thrift.List(i32) {
    var result: thrift.List(i32) = .init(t.allocator);
    for (numbers) |number| try result.append(number);
    return result;
}

fn set(numbers: []const i32) !thrift.Set(i32) {
    var result: thrift.Set(i32) = .init(t.allocator);
    for (numbers) |number| try result.put(number);
    return result;
}

/// Adds the tags and groups in the order of `names`.
fn key(numbers: []const i32, names: []const []const u8) !ck.Key {
    var tags: thrift.Set(thrift.String) = .init(t.allocator);
    var groups: thrift.Map(thrift.String, thrift.List(i32)) = .init(t.allocator);
    for (names) |name| {
        try tags.put(try text(name));
        try groups.put(try text(name), try list(&.{@intCast(name.len)}));
    }
    return .init(t.allocator, .{ .numbers = try list(numbers), .tags = tags, .groups = groups });
}

test "equal containers have equal hashes" {
    var a = try list(&.{ 1, 2, 3 });
    defer a.deinit();
    var b = try list(&.{ 1, 2, 3 });
    defer b.deinit();
    var reversed = try list(&.{ 3, 2, 1 });
    defer reversed.deinit();
    try t.expectEqual(hashOf(a), hashOf(b));
    try t.expect(hashOf(a) != hashOf(reversed));

    // sets and maps are equal whatever the order and the capacity
    var small: thrift.Set(i32) = .init(t.allocator);
    defer small.deinit();
    var large: thrift.Set(i32) = .init(t.allocator);
    defer large.deinit();
    try large.map.ensureTotalCapacity(1000);
    var small_map: thrift.Map(i32, i32) = .init(t.allocator);
    defer small_map.deinit();
    var large_map: thrift.Map(i32, i32) = .init(t.allocator);
    defer large_map.deinit();
    try large_map.map.ensureTotalCapacity(1000);
    var i: i32 = 0;
    while (i < 100) : (i += 1) {
        try small.put(i);
        try large.put(99 - i);
        try small_map.put(i, i * 2);
        try large_map.put(99 - i, (99 - i) * 2);
    }
    try t.expect(small.eql(large));
    try t.expectEqual(hashOf(small), hashOf(large));
    try t.expect(small_map.eql(large_map));
    try t.expectEqual(hashOf(small_map), hashOf(large_map));

    try large.put(100);
    try t.expect(hashOf(small) != hashOf(large));
    try large_map.put(5, 0);
    try t.expect(hashOf(small_map) != hashOf(large_map));
}

test "map hashes tell keys from values" {
    var a: thrift.Map(i32, i32) = .init(t.allocator);
    defer a.deinit();
    var b: thrift.Map(i32, i32) = .init(t.allocator);
    defer b.deinit();
    var c: thrift.Map(i32, i32) = .init(t.allocator);
    defer c.deinit();
    try a.put(1, 2);
    try a.put(3, 4);
    try b.put(2, 1);
    try b.put(4, 3);
    try c.put(1, 4);
    try c.put(3, 2);
    try t.expect(hashOf(a) != hashOf(b));
    try t.expect(hashOf(a) != hashOf(c));
}

test "positive and negative zero are the same key" {
    var ratios: thrift.Set(f64) = .init(t.allocator);
    defer ratios.deinit();
    try ratios.put(0.0);
    try ratios.put(-0.0);
    try t.expectEqual(1, ratios.count());
    try t.expect(ratios.contains(-0.0));

    var a: ck.Key = try .init(t.allocator, .{ .numbers = try list(&.{}), .tags = .init(t.allocator), .groups = .init(t.allocator), .maybe = .init(t.allocator) });
    defer a.deinit();
    try a.maybe.?.append(0.0);
    var b = try a.clone(t.allocator);
    defer b.deinit();
    b.maybe.?.items()[0] = -0.0;
    try t.expect(a.eql(b));
    try t.expectEqual(hashOf(a), hashOf(b));
}

test "structs, unions and containers that hold containers can be keys" {
    var holder: ck.Holder = try .initDefault(t.allocator);
    defer holder.deinit();
    try holder.keys.put(try key(&.{ 1, 2 }, &.{ "a", "bb" }));
    try holder.keys.put(try key(&.{ 1, 2 }, &.{ "bb", "a" })); // the same key
    try holder.keys.put(try key(&.{ 2, 1 }, &.{ "a", "bb" }));
    try t.expectEqual(2, holder.keys.count());

    try holder.by_key.put(try key(&.{7}, &.{ "x", "yy" }), 7);
    try holder.by_choice.put(.{ .numbers = try list(&.{1}) }, 1);
    try holder.by_choice.put(.{ .unique = try set(&.{1}) }, 2);
    try holder.lists.put(try list(&.{ 1, 2 }));
    try holder.by_set.put(try set(&.{ 1, 2, 3 }), 5);
    var map: thrift.Map(i32, i32) = .init(t.allocator);
    try map.put(1, 2);
    try holder.maps.put(map);

    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    const config = thrift.TConfiguration.default;
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer out_inst.deinit();
    var out = out_inst.interface();
    try holder.writeToProtocol(&out);
    try out.flush();
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    var read: ck.Holder = try .readFromProtocol(t.allocator, &in);
    defer read.deinit();
    try t.expect(read.eql(holder));
    try t.expectEqual(hashOf(holder), hashOf(read));

    var wanted = try key(&.{7}, &.{ "yy", "x" });
    defer wanted.deinit();
    try t.expectEqual(7, read.by_key.get(wanted).?);
    var unique = try set(&.{ 3, 1, 2 });
    defer unique.deinit();
    try t.expectEqual(5, read.by_set.get(unique).?);
}
