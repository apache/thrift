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
const constants_demo = @import("constants_demo");
const container_defaults = @import("container_defaults");
const container_keys = @import("container_keys");
const default_values = @import("default_values");
const printing = @import("printing");

const t = std.testing;
const Allocator = std.mem.Allocator;

// std.testing.allocator fails a test that leaks or frees twice.

fn text(contents: []const u8) !thrift.String {
    return .initFromSlice(t.allocator, contents);
}

fn numbers() !thrift.List(i32) {
    var list: thrift.List(i32) = .init(t.allocator);
    try list.append(1);
    try list.append(2);
    return list;
}

fn key(name: []const u8) !container_keys.Key {
    var tags: thrift.Set(thrift.String) = .init(t.allocator);
    try tags.put(try text(name));
    try tags.put(try text("tag"));
    var groups: thrift.Map(thrift.String, thrift.List(i32)) = .init(t.allocator);
    try groups.put(try text(name), try numbers());
    try groups.put(try text("group"), try numbers());
    var maybe: thrift.List(f64) = .init(t.allocator);
    try maybe.append(0.5);
    return .init(t.allocator, .{ .numbers = try numbers(), .tags = tags, .groups = groups, .maybe = maybe });
}

fn holder() !container_keys.Holder {
    var value: container_keys.Holder = try .initDefault(t.allocator);
    try value.keys.put(try key("a"));
    try value.keys.put(try key("b"));
    try value.by_key.put(try key("c"), 1);
    try value.by_choice.put(.{ .numbers = try numbers() }, 1);
    try value.lists.put(try numbers());
    return value;
}

fn everything() !printing.Everything {
    var value: printing.Everything = try .initDefault(t.allocator);
    value.text.deinit();
    value.text = try text("text");
    value.choice = .{ .text = try text("choice") };
    try value.ratios.append(1);
    try value.choices.put(.RED, .{ .text = try text("red") });
    try value.choices.put(.BLUE, .{ .text = try text("blue") });
    return value;
}

fn optionals() !printing.Optionals {
    var value: printing.Optionals = try .init(t.allocator, .{
        .text = try text("text"),
        .choice = .{ .text = try text("choice") },
        .colors = .init(t.allocator),
    });
    try value.colors.?.append(.RED);
    return value;
}

/// Functions without comptime parameters, which checkAllAllocationFailures needs.
fn Attempt(comptime T: type, comptime Protocol: type) type {
    return struct {
        fn clone(allocator: Allocator, value: *const T) !void {
            var copy = try value.clone(allocator);
            copy.deinit();
        }

        fn read(allocator: Allocator, bytes: []const u8) !void {
            return readValue(T, Protocol, allocator, bytes);
        }
    };
}

fn ConstantAttempt(comptime Constant: type) type {
    return struct {
        fn create(allocator: Allocator) !void {
            var value = try Constant.const_value(allocator);
            value.deinit();
        }
    };
}

fn readValue(comptime T: type, comptime Protocol: type, allocator: Allocator, bytes: []const u8) !void {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    try (try transport.writer()).writeAll(bytes);
    var transport_itf = transport.interface();
    const config = thrift.TConfiguration.default;
    var in_inst: Protocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    var value = try T.readFromProtocol(allocator, &in);
    value.deinit();
}

fn expectNoLeaksWhenReading(comptime Protocol: type, value: anytype) !void {
    const T = @TypeOf(value.*);
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    const config = thrift.TConfiguration.default;
    var out_inst: Protocol = try .init(t.allocator, &transport_itf, &config);
    defer out_inst.deinit();
    var out = out_inst.interface();
    try value.writeToProtocol(&out);
    try out.flush();

    const bytes = transport.buffer.written();
    try t.checkAllAllocationFailures(t.allocator, Attempt(T, Protocol).read, .{bytes});
    // a connection can be lost after any byte
    for (0..bytes.len) |length| {
        if (readValue(T, Protocol, t.allocator, bytes[0..length])) |_| {
            return error.TestExpectedError;
        } else |_| {}
    }
}

fn expectNoLeaks(value: anytype) !void {
    const T = @TypeOf(value.*);
    try t.checkAllAllocationFailures(t.allocator, Attempt(T, thrift.TBinaryProtocol).clone, .{value});
    try expectNoLeaksWhenReading(thrift.TBinaryProtocol, value);
    try expectNoLeaksWhenReading(thrift.TCompactProtocol, value);
}

test "nothing leaks when cloning or reading containers fails" {
    var value = try holder();
    defer value.deinit();
    try expectNoLeaks(&value);
}

test "nothing leaks when cloning or reading a struct fails" {
    var value = try everything();
    defer value.deinit();
    try expectNoLeaks(&value);
}

test "nothing leaks when cloning or reading optional fields fails" {
    var value = try optionals();
    defer value.deinit();
    try expectNoLeaks(&value);
}

fn createDefaults(allocator: Allocator) !void {
    var value: container_defaults.Defaults = try .initDefault(allocator);
    value.deinit();
}

test "nothing leaks when creating constants and default values fails" {
    inline for (.{
        constants_demo.ESCAPED_LIST,
        constants_demo.ESCAPED_MAP,
        constants_demo.ESCAPED_STRUCT,
        constants_demo.GEN_MAPMAP,
        constants_demo.GEN_THING,
        constants_demo.GEN_WHAT,
        default_values.TEXT_CHOICE,
    }) |Constant| {
        try t.checkAllAllocationFailures(t.allocator, ConstantAttempt(Constant).create, .{});
    }
    try t.checkAllAllocationFailures(t.allocator, createDefaults, .{});
}
