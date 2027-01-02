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
const p = @import("printing");

const t = std.testing;

fn text(contents: []const u8) !thrift.String {
    return .initFromSlice(t.allocator, contents);
}

test "structs with every kind of field can be printed" {
    var value: p.Everything = try .initDefault(t.allocator);
    defer value.deinit();
    value.flag = true;
    value.number = -5;
    value.ratio = 2.5;
    value.text.deinit();
    value.text = try text("hello");
    value.color = .BLUE;
    value.choice = .{ .ratio = 0.5 };
    try value.ratios.append(1);
    try value.ratios.append(1.25);
    try value.choices.put(.RED, .{ .text = try text("red") });
    try value.colors.put(.BLUE);
    value.failure.code = 7;

    const expected = "{ flag = true, number = -5, ratio = 2.5, text = hello, " ++
        "id = 00000000-0000-0000-0000-000000000000, color = BLUE, empty = { }, " ++
        "choice = { ratio = 0.5 }, ratios = List(f64){1, 1.25}, " ++
        "choices = Map(printing.Color, printing.Choice){RED: { text = red }}, " ++
        "colors = Set(printing.Color){BLUE}, failure = { code = 7, }, }";
    try t.expectFmt(expected, "{f}", .{value});
}

test "optional fields can be printed" {
    var value: p.Optionals = try .init(t.allocator, .{});
    defer value.deinit();
    try t.expectFmt("{ number = null, ratio = null, text = null, color = null, " ++
        "empty = null, choice = null, colors = null, }", "{f}", .{value});

    value.number = 1;
    value.ratio = 1.5;
    value.text = try text("x");
    value.color = .RED;
    value.empty = .{};
    value.choice = .{ .empty = .{} };
    value.colors = .init(t.allocator);
    try value.colors.?.append(.RED);
    try t.expectFmt("{ number = 1, ratio = 1.5, text = x, color = RED, " ++
        "empty = { }, choice = { empty = { } }, colors = List(printing.Color){RED}, }", "{f}", .{value});
}

test "values that the IDL does not know can be printed" {
    const unknown: p.Color = @fromBackingInt(99);
    var value: p.Optionals = try .init(t.allocator, .{ .color = unknown, .choice = ._unknown });
    defer value.deinit();
    value.colors = .init(t.allocator);
    try value.colors.?.append(unknown);
    try t.expectFmt("{ number = null, ratio = null, text = null, color = 99, " ++
        "empty = null, choice = { _unknown }, colors = List(printing.Color){99}, }", "{f}", .{value});
}
