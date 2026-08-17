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
const includes = @import("upper_case_includes");

const t = std.testing;

const Shared = includes.shared_types_SharedTypes.Shared;
const Base = includes.BaseTypes.Base;

fn base(text: []const u8) !Base {
    return .init(t.allocator, .{ .text = try .initFromSlice(t.allocator, text) });
}

fn shared(text: []const u8) !Shared {
    return .init(t.allocator, .{ .base = try base(text), .level = .LOW });
}

test "types from files with upper-case and dotted names can be used" {
    var many: thrift.List(Shared) = .init(t.allocator);
    try many.append(try shared("many"));
    var user: includes.User = try .init(t.allocator, .{
        .shared = try shared("shared"),
        .maybe = try shared("maybe"),
        .many = many,
        // only SharedTypes.thrift includes the file that declares this type
        .aliased = try base("aliased"),
        .dotted = try .init(t.allocator, .{ .number = 3 }),
        .other = try .init(t.allocator, .{ .other = 4 }),
    });
    defer user.deinit();

    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    const config = thrift.TConfiguration.default;
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer out_inst.deinit();
    var out = out_inst.interface();
    try user.writeToProtocol(&out);
    try out.flush();
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    var read: includes.User = try .readFromProtocol(t.allocator, &in);
    defer read.deinit();

    try t.expect(read.eql(user));
    try t.expectEqualStrings("aliased", read.aliased.text.contents);
    try t.expectEqual(3, read.dotted.number);
    try t.expectEqual(4, read.other.other);
    try t.expectEqual(.LOW, read.maybe.?.level);
}

test "constants of types from files with upper-case names can be used" {
    var value = try includes.SHARED.const_value(t.allocator);
    defer value.deinit();
    try t.expectEqualStrings("constant", value.base.text.contents);
}

const Handler = struct {
    pub fn echo(_: *Handler, value: Shared) !includes.shared_types_SharedTypes.SharedServiceEchoResult {
        return .success(try value.clone(t.allocator));
    }
    pub fn alias(_: *Handler, _: Base) !includes.UserServiceAliasResult {
        return .fail(.{ .error_ = try .init(t.allocator, .{ .message = try .initFromSlice(t.allocator, "no") }) });
    }
};

test "services can extend a service from a file with an upper-case name" {
    const config = thrift.TConfiguration.default;
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer out_inst.deinit();
    var out = out_inst.interface();

    var value = try shared("ping");
    defer value.deinit();
    var args: includes.shared_types_SharedTypes.SharedServiceEchoArgs = .{ .shared = value };
    try out.writeMessageBegin(.{ .allocator = undefined, .name = "echo", .msgType = .Call, .sequenceNumber = 1 });
    try args.writeToProtocol(&out);
    try out.writeMessageEnd();
    try out.flush();

    var replies: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer replies.deinit();
    var replies_itf = replies.interface();
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    var reply_inst: thrift.TBinaryProtocol = try .init(t.allocator, &replies_itf, &config);
    defer reply_inst.deinit();
    var reply = reply_inst.interface();
    var handler: Handler = .{};
    var handler_itf = includes.UserServiceHandler.init(&handler);
    var processor: includes.UserServiceProcessor = .{ .allocator = t.allocator, .handler = &handler_itf };
    try processor.process(&in, &reply);

    // the client sends the same call again and then finds the reply to the first one
    var client_in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &replies_itf, &config);
    defer client_in_inst.deinit();
    var client_in = client_in_inst.interface();
    var client: includes.TUserServiceClient = .init(t.allocator, &client_in, &out);
    var result = try client.echo(value);
    defer result.deinit();
    try t.expect(result.result.eql(value));
}
