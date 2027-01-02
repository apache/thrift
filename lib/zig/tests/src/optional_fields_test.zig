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
const of = @import("optional_fields");

const t = std.testing;

fn string(text: []const u8) !thrift.String {
    return .initFromSlice(t.allocator, text);
}

fn inner(text: []const u8, number: i32) !of.Inner {
    return .init(t.allocator, .{ .text = try string(text), .number = number });
}

fn filled() !of.Optionals {
    var numbers: thrift.List(i32) = .init(t.allocator);
    try numbers.append(1);
    try numbers.append(2);
    var inners: thrift.List(of.Inner) = .init(t.allocator);
    try inners.append(try inner("in list", 3));
    var tags: thrift.Set(thrift.String) = .init(t.allocator);
    try tags.put(try string("tag"));
    var by_name: thrift.Map(thrift.String, of.Inner) = .init(t.allocator);
    try by_name.put(try string("key"), try inner("in map", 4));
    var names: thrift.List(thrift.String) = .init(t.allocator);
    try names.append(try string("name"));

    return .init(t.allocator, .{
        .inner = try inner("inner", 5),
        .aliased = try inner("aliased", 6),
        .choice = .{ .text = try string("choice") },
        .failure = try .init(t.allocator, .{ .message = try string("failure") }),
        .numbers = numbers,
        .inners = inners,
        .tags = tags,
        .by_name = by_name,
        .names = names,
        .text = try string("text"),
        .with_default = try inner("replaced", 7),
    });
}

fn roundTrip(value: anytype) !@TypeOf(value.*) {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    var config = thrift.TConfiguration.default;

    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer out_inst.deinit();
    var out = out_inst.interface();
    try value.writeToProtocol(&out);
    try out.flush();

    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    var decoded = try @TypeOf(value.*).readFromProtocol(t.allocator, &in);
    errdefer decoded.deinit();
    try transport.expectFullyConsumed();
    return decoded;
}

test "optional struct, union and container fields that are set" {
    var value = try filled();
    defer value.deinit();
    try t.expectEqualStrings("inner", value.inner.?.text.contents);
    try t.expectEqualStrings("replaced", value.with_default.?.text.contents);

    var copy = try value.clone(t.allocator);
    defer copy.deinit();
    try t.expect(value.eql(copy));

    var decoded = try roundTrip(&value);
    defer decoded.deinit();
    try t.expect(value.eql(decoded));

    decoded.inner.?.number += 1;
    try t.expect(!value.eql(decoded));
}

test "optional struct, union and container fields that are not set" {
    var value = try of.Optionals.init(t.allocator, .{});
    defer value.deinit();
    try t.expect(value.inner == null);
    try t.expect(value.choice == null);
    try t.expect(value.numbers == null);
    try t.expectEqualStrings("default", value.with_default.?.text.contents);

    var copy = try value.clone(t.allocator);
    defer copy.deinit();
    try t.expect(value.eql(copy));

    var decoded = try roundTrip(&value);
    defer decoded.deinit();
    try t.expect(value.eql(decoded));
}

test "putting an equal struct into a set or as a map key keeps one and frees the other" {
    var inner_set: thrift.Set(of.Inner) = .init(t.allocator);
    try inner_set.put(try inner("a", 1));
    try inner_set.put(try inner("a", 1));
    try inner_set.put(try inner("b", 1));
    try t.expectEqual(2, inner_set.count());

    var inner_map: thrift.Map(of.Inner, of.Inner) = .init(t.allocator);
    try inner_map.put(try inner("key", 1), try inner("old", 2));
    try inner_map.put(try inner("key", 1), try inner("new", 3));
    try t.expectEqual(1, inner_map.count());

    var value = try of.Keyed.init(t.allocator, .{ .inner_set = inner_set, .inner_map = inner_map });
    defer value.deinit();
    var key = try inner("key", 1);
    defer key.deinit();
    try t.expectEqualStrings("new", value.inner_map.get(key).?.text.contents);

    var copy = try value.clone(t.allocator);
    defer copy.deinit();
    try t.expect(value.eql(copy));

    var decoded = try roundTrip(&value);
    defer decoded.deinit();
    try t.expect(value.eql(decoded));
}

test "a struct with only an optional struct that needs no allocator" {
    var value = try of.OnlyOptionalStruct.init(t.allocator, .{ .plain = try .init(t.allocator, .{ .number = 1 }) });
    defer value.deinit();
    try t.expectEqual(@as(i32, 1), value.plain.?.number);
}
