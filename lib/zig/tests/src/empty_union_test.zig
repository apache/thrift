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
const eu = @import("empty_union");

const t = std.testing;

test "an empty union can be copied, compared, hashed and printed" {
    var value: eu.Nothing = try .initDefault(t.allocator);
    defer value.deinit();
    var copy = try value.clone(t.allocator);
    defer copy.deinit();
    try t.expect(value.eql(copy));
    var hasher = std.hash.Wyhash.init(0);
    value.hash(&hasher);
    var buffer: [32]u8 = undefined;
    try t.expectEqualStrings("{ _unknown }", try std.fmt.bufPrint(&buffer, "{f}", .{value}));
}

test "an empty union skips the fields it receives" {
    const config: thrift.TConfiguration = .default;
    var memory: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer memory.deinit();
    var transport = memory.interface();
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport, &config);
    defer out_inst.deinit();
    var out = out_inst.interface();

    var holder = try eu.Holder.init(t.allocator, .{ .nothing = ._unknown, .after = 7 });
    defer holder.deinit();
    try holder.writeToProtocol(&out);
    try out.writeStructBegin(.{ .allocator = undefined, .name = "" });
    try out.writeFieldBegin(.{ .allocator = undefined, .name = "", .fieldType = .I32, .id = 1 });
    try out.writeI32(5);
    try out.writeFieldEnd();
    try out.writeFieldStop();
    try out.writeStructEnd();

    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    var read = try eu.Holder.readFromProtocol(t.allocator, &in);
    defer read.deinit();
    try t.expect(holder.eql(read));
    var nothing = try eu.Nothing.readFromProtocol(t.allocator, &in);
    defer nothing.deinit();
    try t.expect(nothing == ._unknown);
    try memory.expectFullyConsumed();
}
