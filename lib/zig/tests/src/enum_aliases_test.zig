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
const ea = @import("enum_aliases");

const t = std.testing;

fn describe(status: ea.Status) []const u8 {
    return switch (status) {
        .ENABLED => "on",
        .error_ => "off",
        else => "other",
    };
}

test "enum names with the same value are equal" {
    try t.expectEqual(ea.Status.ACTIVE, ea.Status.ENABLED);
    try t.expectEqual(ea.Status.INACTIVE, ea.Status.error_);
    try t.expectEqual(1, @backingInt(ea.Status.ENABLED));
    try t.expectEqual(3, @backingInt(ea.Status.LAST));
    try t.expectEqual(-1, @backingInt(ea.Negative.ALSO_MINUS_ONE));
    try t.expectEqual(ea.Negative.ZERO, ea.Negative.ALSO_ZERO);
    try t.expectEqualStrings("on", describe(.ACTIVE));
    try t.expectEqualStrings("off", describe(.INACTIVE));
}

test "constants and defaults can use any of the names" {
    try t.expectEqual(ea.Status.ACTIVE, ea.CURRENT);
    var labels = try ea.LABELS.const_value(t.allocator);
    defer labels.deinit();
    try t.expectEqual(2, labels.count());
    try t.expectEqualStrings("on", labels.get(.ACTIVE).?.contents);
    try t.expectEqualStrings("off", labels.get(.INACTIVE).?.contents);

    var account: ea.Account = try .init(t.allocator, .{ .unset = .error_ });
    defer account.deinit();
    try t.expectEqual(ea.Status.ACTIVE, account.status);
    try t.expectEqual(ea.Status.INACTIVE, account.previous);
}

test "aliased enum values survive a round trip" {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    const config = thrift.TConfiguration.default;
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer out_inst.deinit();
    var out = out_inst.interface();
    var account: ea.Account = try .init(t.allocator, .{ .status = .LAST, .previous = .ENABLED, .unset = .error_ });
    defer account.deinit();
    try account.writeToProtocol(&out);
    try out.flush();

    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    var read: ea.Account = try .readFromProtocol(t.allocator, &in);
    defer read.deinit();
    try t.expect(read.eql(account));
    try t.expectEqual(ea.Status.LAST, read.status);
    try t.expectEqual(ea.Status.ACTIVE, read.previous);
    try t.expectEqual(ea.Status.INACTIVE, read.unset);
}

test "enum names can match the enum itself and the imports" {
    try t.expectEqual(ea.Clash.FIRST, ea.Clash.Clash);
    try t.expectEqual(ea.Clash.FIRST, ea.Clash.self_);
    try t.expectEqual(ea.Clash.FIRST, ea.Clash.std_);
    try t.expectEqual(ea.Clash.FIRST, ea.Clash.thrift_);

    var clashes = try ea.CLASHES.const_value(t.allocator);
    defer clashes.deinit();
    try t.expectEqual(4, clashes.count());

    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    const config = thrift.TConfiguration.default;
    var prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer prot_inst.deinit();
    var prot = prot_inst.interface();
    var holder: ea.ClashHolder = try .init(t.allocator, .{ .other = .OTHER });
    defer holder.deinit();
    try holder.writeToProtocol(&prot);
    try prot.flush();

    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    var read: ea.ClashHolder = try .readFromProtocol(t.allocator, &in);
    defer read.deinit();
    try t.expectEqual(ea.Clash.FIRST, read.own);
    try t.expectEqual(ea.Clash.FIRST, read.library);
    try t.expectEqual(ea.Clash.OTHER, read.other);
}
