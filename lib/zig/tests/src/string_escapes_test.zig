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
const escapes = @import("string_escapes");

const t = std.testing;
const SEPARATED = "a\x01b\x7fc";

test "constants keep control characters" {
    var text = try escapes.SEPARATED.const_value(t.allocator);
    defer text.deinit();
    try t.expectEqualStrings(SEPARATED, text.contents);

    var data = try escapes.SEPARATED_BYTES.const_value(t.allocator);
    defer data.deinit();
    try t.expectEqualStrings(SEPARATED, data.contents);

    var printable = try escapes.PRINTABLE.const_value(t.allocator);
    defer printable.deinit();
    try t.expectEqualStrings("tab\tnewline\nquote\"backslash\\ é", printable.contents);
}

test "field defaults keep control characters" {
    var value = try escapes.Defaults.init(t.allocator, .{});
    defer value.deinit();
    try t.expectEqualStrings(SEPARATED, value.text.contents);
    try t.expectEqualStrings(SEPARATED, value.data.contents);
}

test "doc comments can hold control characters" {
    // Zig rejects the whole file if one of them ends up in a comment.
    try t.expectEqual(escapes.Documented.A, escapes.Documented.B);
}
