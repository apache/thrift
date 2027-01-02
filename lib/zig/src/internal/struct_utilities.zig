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

pub fn hash(hasher: anytype, v: anytype) void {
    switch (@typeInfo(@TypeOf(v))) {
        .int, .@"enum", .bool => std.hash.autoHash(hasher, v),
        // 0.0 and -0.0 are equal, so they need the same hash
        .float => std.hash.autoHash(hasher, @as(u64, @bitCast(if (v == 0) 0 else v))),
        .@"struct", .@"union" => v.hash(hasher),
        .pointer => |ptr| {
            switch (ptr.size) {
                .one => hash(hasher, v.*),
                else => @compileError("unsupported pointer kind: " ++ @typeName(@TypeOf(v))),
            }
        },
        .optional => {
            if (v) |val| {
                hash(hasher, val);
            }
        },
        else => @compileError("Hashing for type " ++ @typeName(@TypeOf(v)) ++ " not supported."),
    }
}

pub fn eql(a: anytype, b: anytype) bool {
    comptime if (@TypeOf(a) != @TypeOf(b)) {
        @compileError("types up for comparison cannot be different");
    };

    switch (@typeInfo(@TypeOf(a))) {
        .int, .float, .@"enum", .bool => return a == b,
        .@"struct", .@"union" => return a.eql(b),
        .pointer => |ptr| {
            switch (ptr.size) {
                .one => return eql(a.*, b.*),
                else => @compileError("unsupported pointer kind: " ++ @typeName(@TypeOf(a))),
            }
        },
        .optional => {
            if (a) |val| {
                if (b) |b_val| return eql(val, b_val);
                return false;
            }
            return b == null;
        },
        else => @compileError("Equality for type " ++ @typeName(@TypeOf(a)) ++ " not supported."),
    }
}

pub fn unionHash(hasher: anytype, v: anytype) void {
    switch (v) {
        inline else => |val, tag| {
            std.hash.autoHash(hasher, @backingInt(tag));
            switch (@typeInfo(@TypeOf(val))) {
                .void => {},
                else => hash(hasher, val),
            }
        },
    }
}

pub fn unionEql(a: anytype, b: anytype) bool {
    comptime if (@TypeOf(a) != @TypeOf(b)) {
        @compileError("types up for comparison cannot be different");
    };

    switch (a) {
        inline else => |a_val, a_tag| {
            if (std.meta.activeTag(b) != a_tag) return false;
            switch (@typeInfo(@TypeOf(a_val))) {
                .void => return true,
                else => return eql(a_val, @field(b, @tagName(a_tag))),
            }
        },
    }
}

/// Prints any value that a generated type can hold.
pub fn format(writer: *std.Io.Writer, v: anytype) std.Io.Writer.Error!void {
    switch (@typeInfo(@TypeOf(v))) {
        .int, .float => try writer.print("{d}", .{v}),
        .bool => try writer.print("{}", .{v}),
        // Peers with a newer IDL can send values that have no name here.
        .@"enum" => if (std.enums.tagName(@TypeOf(v), v)) |name|
            try writer.writeAll(name)
        else
            try writer.print("{d}", .{@backingInt(v)}),
        .@"struct", .@"union" => try writer.print("{f}", .{v}),
        .optional => if (v) |val| try format(writer, val) else try writer.writeAll("null"),
        else => @compileError("Printing for type " ++ @typeName(@TypeOf(v)) ++ " not supported."),
    }
}

pub fn unionFormat(writer: *std.Io.Writer, v: anytype) std.Io.Writer.Error!void {
    switch (v) {
        inline else => |val, tag| {
            try writer.writeAll("{ " ++ @tagName(tag));
            if (@TypeOf(val) != void) {
                try writer.writeAll(" = ");
                try format(writer, val);
            }
            try writer.writeAll(" }");
        },
    }
}
