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
const common = @import("same_name");

const t = std.testing;

test "files with the same name can include each other" {
    // x/common.thrift is included directly and by other.thrift: both have to mean the same type.
    const x: common.x_common.FromX = try .init(t.allocator, .{});
    var holder: common.Holder = try .init(t.allocator, .{
        .x = x,
        .y = try .init(t.allocator, .{ .text = try .initFromSlice(t.allocator, "text") }),
        .nested = try .init(t.allocator, .{ .x = x }),
    });
    defer holder.deinit();
    try t.expectEqual(common.x_common.Color.RED, holder.color);
    try t.expectEqual(common.x_common.Color.GREEN, holder.nested.x.color);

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
    var read: common.Holder = try .readFromProtocol(t.allocator, &in);
    defer read.deinit();
    try t.expect(read.eql(holder));
}

test "constants can use a type from a file with the same name" {
    var value: common.y_types_common.FromY = try common.TEXT.const_value(t.allocator);
    defer value.deinit();
    try t.expectEqualStrings("constant", value.text.contents);
}

const Handler = struct {
    pub fn getX(_: *Handler) !common.x_common.XServiceGetXResult {
        return .success(try .init(t.allocator, .{}));
    }
    pub fn getY(_: *Handler) !common.RootServiceGetYResult {
        return .success(try common.TEXT.const_value(t.allocator));
    }
};

test "services can extend a service from a file with the same name" {
    var handler: Handler = .{};
    const itf: common.RootServiceHandler = .init(&handler);
    _ = itf;
    _ = &common.TRootServiceClient.getX;
    _ = &common.TRootServiceClient.getY;
}
