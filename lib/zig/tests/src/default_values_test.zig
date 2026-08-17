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
const dv = @import("default_values");

const t = std.testing;

/// Reads a T from a struct that has no fields on the wire.
fn readEmpty(comptime T: type) !T {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();

    var config = thrift.TConfiguration.default;
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer out_inst.deinit();
    try out_inst.writeStructBegin(.{ .allocator = undefined, .name = "" });
    try out_inst.writeFieldStop();
    try out_inst.writeStructEnd();
    try out_inst.flush();

    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in_prot = in_inst.interface();
    return try T.readFromProtocol(t.allocator, &in_prot);
}

test "double constants keep their exact value" {
    try t.expectEqual(@as(f64, 3.0), dv.INT_DOUBLE);
    try t.expectEqual(@as(f64, -7.0), dv.NEGATIVE_INT_DOUBLE);
    try t.expectEqual(@as(f64, 0.0), dv.NEGATIVE_ZERO_DOUBLE);
    try t.expect(std.math.signbit(dv.NEGATIVE_ZERO_DOUBLE));
    try t.expectEqual(@as(f64, 3.14159265358979), dv.PI);
    try t.expectEqual(@as(f64, 0.30000000000000004), dv.SUM);
    try t.expectEqual(@as(f64, 1.5e-20), dv.SMALL);
    try t.expectEqual(std.math.floatMax(f64), dv.LARGE);
    try t.expectEqual(std.math.inf(f64), dv.INFINITE);
    try t.expectEqual(-std.math.inf(f64), dv.NEGATIVE_INFINITE);

    var doubles = try dv.DOUBLES.const_value(t.allocator);
    defer doubles.deinit();
    try t.expectEqualSlices(f64, &.{ 1.0, 2.123456789 }, doubles.items());
}

fn expectDoubles(value: dv.Doubles) !void {
    try t.expectEqual(@as(f64, 1.0), value.from_int);
    try t.expectEqual(@as(f64, 3.14159265358979), value.pi);
    try t.expectEqual(@as(f64, 1.5e-20), value.small);
    try t.expectEqual(std.math.inf(f64), value.infinite);
    try t.expectEqual(@as(?f64, 5.0), value.maybe);
}

test "double field defaults keep their exact value" {
    var value = try dv.Doubles.init(t.allocator, .{});
    defer value.deinit();
    try expectDoubles(value);

    var read = try readEmpty(dv.Doubles);
    defer read.deinit();
    try expectDoubles(read);
}

fn expectOuter(value: dv.Outer) !void {
    try t.expectEqualStrings("custom", value.custom.a.contents);
    try t.expectEqual(@as(i32, 9), value.custom.n);
    try t.expectEqualStrings("", value.custom.plain.contents);
    try t.expectEqual(@as(f64, 1.0), value.custom.ratio);
    try t.expectEqual(dv.Color.BLUE, value.custom.color);
    try t.expectEqualSlices(i32, &.{ 4, 5 }, value.custom.numbers.items());

    try t.expectEqualStrings("x", value.aliased.a.contents);
    try t.expectEqualStrings("p", value.aliased.plain.contents);

    try t.expectEqual(@as(i32, 11), value.nested.inner.n);
    try t.expectEqualStrings("x", value.nested.inner.a.contents);
    try t.expectEqual(@as(i32, 0), value.nested.n);

    try t.expectEqual(@as(i32, 1), value.point.x);
    try t.expectEqual(@as(i32, 20), value.point.y);
    try t.expectEqualStrings("boom", value.failure.message.contents);

    try t.expectEqualStrings("t", value.text.text.contents);
    try t.expectEqual(@as(i32, 8), value.nested_choice.point.x);
    try t.expectEqual(@as(i32, 2), value.nested_choice.point.y);

    try t.expectEqualStrings("x", value.untouched.a.contents);
    try t.expectEqual(@as(i32, 3), value.untouched.n);
}

test "struct field defaults use the value declared in the IDL" {
    const untouched = try dv.Inner.init(t.allocator, .{
        .plain = try .initFromSlice(t.allocator, ""),
        .numbers = .init(t.allocator),
    });
    var value = try dv.Outer.init(t.allocator, .{ .untouched = untouched });
    defer value.deinit();
    try expectOuter(value);
}

test "struct field defaults are applied when the field is absent on the wire" {
    var value = try readEmpty(dv.Outer);
    defer value.deinit();
    try expectOuter(value);
}

test "union defaults and constants hold the declared field" {
    var holder = try dv.ScalarHolder.init(t.allocator, .{});
    defer holder.deinit();
    try t.expectEqual(@as(i32, 6), holder.scalar.number);

    var text = try dv.TEXT_CHOICE.const_value(t.allocator);
    defer text.deinit();
    try t.expectEqualStrings("hello", text.text.contents);

    var scalar = try dv.SCALAR.const_value(t.allocator);
    defer scalar.deinit();
    try t.expectEqual(@as(f64, 2.0), scalar.ratio);
}
