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
const nc = @import("name_clashes");

const t = std.testing;

/// Makes the compiler analyze all public functions of T that are not generic.
fn analyze(comptime T: type) void {
    inline for (comptime std.meta.declarations(T)) |decl| {
        _ = &@field(T, decl);
    }
}

fn text(contents: []const u8) !thrift.String {
    return .initFromSlice(t.allocator, contents);
}

/// Writes `value` and reads it back.
fn roundTrip(value: anytype) !@TypeOf(value.*) {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    const config = thrift.TConfiguration.default;
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer out_inst.deinit();
    var out = out_inst.interface();
    try value.writeToProtocol(&out);
    try out.flush();
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    return @TypeOf(value.*).readFromProtocol(t.allocator, &in);
}

test "types with clashing names compile" {
    analyze(nc.Allocator);
    analyze(nc.TType);
    analyze(nc.InitArgs);
    analyze(nc.T);
    analyze(nc.TProtocol);
    analyze(nc.Shape);
    analyze(nc.UsesTypes);
    analyze(nc.Plain);
    analyze(nc.Optional);
    analyze(nc.Choice);
    analyze(nc.Siblings);
    analyze(nc.field_value);
    analyze(nc.read_value);
    analyze(nc.retval);
    analyze(nc.payload);
    analyze(nc.thrift_);
    analyze(nc.__args_);
    analyze(nc.TClashesClient);
    analyze(nc.ClashesProcessor);
    try t.expectEqual(2, @backingInt(nc.writer.result));
}

test "constants with clashing names compile" {
    try t.expectEqual(5, nc.t);
    try t.expectEqual(1, nc.some_number);
    try t.expectEqual(2, nc.someNumber);
    var result = try nc.result.const_value(t.allocator);
    defer result.deinit();
    try t.expectEqualSlices(i32, &.{1}, result.items());
    var lists = try nc.lists.const_value(t.allocator);
    defer lists.deinit();
    try t.expectEqualSlices(i32, &.{ 1, 2 }, lists.items());
}

test "fields with clashing names keep their own values" {
    var value: nc.Siblings = try .init(t.allocator, .{
        .clone_ = 1,
        .clone__ = 2,
        .clone___ = 3,
        .error_ = try text("four"),
        .error__ = try text("five"),
        .__ = 6,
        .___ = 7,
        .__isset_ = 8,
        .__allocator__ = 9,
    });
    defer value.deinit();
    var read = try roundTrip(&value);
    defer read.deinit();
    try t.expect(read.eql(value));
    try t.expectEqual(1, read.clone_);
    try t.expectEqual(2, read.clone__);
    try t.expectEqual(3, read.clone___);
    try t.expectEqualStrings("four", read.error_.?.contents);
    try t.expectEqualStrings("five", read.error__.?.contents);
    try t.expectEqual(6, read.__);
    try t.expectEqual(7, read.___);
    try t.expectEqual(8, read.__isset_);
    try t.expectEqual(9, read.__allocator__);

    var copy = try read.clone(t.allocator);
    defer copy.deinit();
    copy.error__.?.deinit();
    copy.error__ = try text("other");
    try t.expect(!copy.eql(value));

    try t.expectEqual(1, @backingInt(nc.SiblingValues.type_));
    try t.expectEqual(2, @backingInt(nc.SiblingValues.type__));
    try t.expectEqual(3, @backingInt(nc.SiblingValues.type___));
}

const Handler = struct {
    initialized: i32 = 0,

    pub fn ping(_: *Handler, value: nc.Data, second: i32, third: i32, fourth: i32) !nc.CallsPingResult {
        try t.expectEqualStrings("in", value.text.contents);
        try t.expectEqualSlices(i32, &.{ 2, 3, 4 }, &.{ second, third, fourth });
        return .success(try .init(t.allocator, .{ .text = try text("out") }));
    }
    pub fn pingFn(_: *Handler, value: i32) !nc.CallsPingFnResult {
        return .success(value + 1);
    }
    pub fn getUser(_: *Handler, value: i32) !nc.CallsGetUserResult {
        return .success(value + 10);
    }
    pub fn get_user(_: *Handler, value: i32) !nc.CallsGetUser_Result {
        return .success(value + 20);
    }
    pub fn Shape_(_: *Handler, _: nc.Shape) !nc.CallsShapeResult {
        return .fail(.{ ._unknown_ = try .init(t.allocator, .{ .message = try text("no shape") }) });
    }
    pub fn init_(self: *Handler, value: i32) !void {
        self.initialized = value;
    }
    pub fn more(_: *Handler, value: nc.payload_.Included) !nc.MoreCallsMoreResult {
        return .success(try value.clone(t.allocator));
    }
};

/// Sends one call through the generated client, processor and handler.
fn call(handler: *Handler, comptime method: []const u8, args: anytype) !Return(method) {
    const config = thrift.TConfiguration.default;
    var requests: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer requests.deinit();
    var requests_itf = requests.interface();
    var replies: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer replies.deinit();
    var replies_itf = replies.interface();

    var client_out: thrift.TBinaryProtocol = try .init(t.allocator, &requests_itf, &config);
    defer client_out.deinit();
    var client_out_itf = client_out.interface();

    // There is no reply yet, so this call fails after it has sent the request.
    {
        var none: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
        defer none.deinit();
        var none_itf = none.interface();
        var none_in: thrift.TBinaryProtocol = try .init(t.allocator, &none_itf, &config);
        defer none_in.deinit();
        var none_in_itf = none_in.interface();
        var client: nc.TMoreCallsClient = .init(t.allocator, &none_in_itf, &client_out_itf);
        const sent = @call(.auto, @field(nc.TMoreCallsClient, method), .{&client} ++ args);
        if (Return(method) == void) try sent else if (sent) |_| return error.TestUnexpectedResult else |_| {}
    }

    var server_in: thrift.TBinaryProtocol = try .init(t.allocator, &requests_itf, &config);
    defer server_in.deinit();
    var server_in_itf = server_in.interface();
    var server_out: thrift.TBinaryProtocol = try .init(t.allocator, &replies_itf, &config);
    defer server_out.deinit();
    var server_out_itf = server_out.interface();
    var handler_itf = nc.MoreCallsHandler.init(handler);
    var processor: nc.MoreCallsProcessor = .{ .allocator = t.allocator, .handler = &handler_itf };
    try processor.process(&server_in_itf, &server_out_itf);
    if (Return(method) == void) return;

    var client_in: thrift.TBinaryProtocol = try .init(t.allocator, &replies_itf, &config);
    defer client_in.deinit();
    var client_in_itf = client_in.interface();
    var client: nc.TMoreCallsClient = .init(t.allocator, &client_in_itf, &client_out_itf);
    return @call(.auto, @field(nc.TMoreCallsClient, method), .{&client} ++ args);
}

fn Return(comptime method: []const u8) type {
    const Result = @typeInfo(@TypeOf(@field(nc.TMoreCallsClient, method))).@"fn".return_type.?;
    return @typeInfo(Result).error_union.payload;
}

test "methods and parameters with clashing names can be called" {
    var handler: Handler = .{};

    var in: nc.Data = try .init(t.allocator, .{ .text = try text("in") });
    defer in.deinit();
    var pong = try call(&handler, "ping", .{ in, 2, 3, 4 });
    defer pong.deinit();
    try t.expectEqualStrings("out", pong.result.text.contents);

    try t.expectEqual(2, (try call(&handler, "pingFn", .{1})).result);
    try t.expectEqual(11, (try call(&handler, "getUser", .{1})).result);
    try t.expectEqual(21, (try call(&handler, "get_user", .{1})).result);

    var shape: nc.Shape = try .init(t.allocator, .{ .Shape = null });
    defer shape.deinit();
    var failed = try call(&handler, "Shape_", .{shape});
    defer failed.deinit();
    try t.expectEqualStrings("no shape", failed.err._unknown_.message.contents);

    try call(&handler, "init_", .{7});
    try t.expectEqual(7, handler.initialized);

    var included: nc.payload_.Included = try .init(t.allocator, .{ .text = try text("inc") });
    defer included.deinit();
    var more = try call(&handler, "more", .{included});
    defer more.deinit();
    try t.expectEqualStrings("inc", more.result.text.contents);
}
