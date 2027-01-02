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
const oneway_test = @import("oneway_test");
const thrift_test = @import("thrift_test");
const constants_demo = @import("constants_demo");

const t = std.testing;

const LongStringHandler = struct {
    pub fn secondtestString(_: *LongStringHandler, _: thrift.String) !thrift_test.SecondServiceSecondtestStringResult {
        const long: [100]u8 = @splat('x');
        return .success(try .initFromSlice(t.allocator, &long));
    }
};

const UndeclaredFailureHandler = struct {
    pub fn fire(_: *UndeclaredFailureHandler, _: i32) !void {}

    pub fn ping(_: *UndeclaredFailureHandler, _: i32) !oneway_test.OnewayServicePingResult {
        return .fail({});
    }
};

/// Writes a call to `request` and lets `processor` answer it on `reply`.
fn processCall(
    processor: anytype,
    name: []const u8,
    msg_type: thrift.protocol.TMessageType,
    args: anytype,
    reply: *thrift.transport.TTestingMemoryTransport,
    reply_config: *const thrift.TConfiguration,
) !void {
    var request: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer request.deinit();
    var request_itf = request.interface();
    var config = thrift.TConfiguration.default;

    var call_inst: thrift.TBinaryProtocol = try .init(t.allocator, &request_itf, &config);
    defer call_inst.deinit();
    var call = call_inst.interface();
    try call.writeMessageBegin(.{
        .allocator = undefined,
        .name = name,
        .msgType = msg_type,
        .sequenceNumber = 5,
    });
    try args.writeToProtocol(&call);
    try call.writeMessageEnd();
    try call.flush();

    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &request_itf, &config);
    defer in_inst.deinit();
    var in_prot = in_inst.interface();

    var reply_itf = reply.interface();
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &reply_itf, reply_config);
    defer out_inst.deinit();
    var out_prot = out_inst.interface();

    try processor.process(&in_prot, &out_prot);
}

test "a reply that fails part way is not followed by an exception message" {
    var stub: LongStringHandler = .{};
    var handler = thrift_test.SecondServiceHandler.init(&stub);
    var processor = thrift_test.SecondServiceProcessor{
        .allocator = t.allocator,
        .handler = &handler,
    };

    var reply: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer reply.deinit();

    // Large enough for the method name, too small for the returned string.
    const reply_config: thrift.TConfiguration = .{ .maxMessageSize = 50 };
    var thing: thrift.String = try .initFromSlice(t.allocator, "a");
    defer thing.deinit();
    var args = thrift_test.SecondServiceSecondtestStringArgs{ .thing = thing };

    // The error reaches the server, which then drops the connection.
    try t.expectError(
        thrift.server.OutboundWriteFailed.OutboundWriteFailed,
        processCall(&processor, "secondtestString", .Call, &args, &reply, &reply_config),
    );

    var config = thrift.TConfiguration.default;
    var reply_itf = reply.interface();
    var response_inst: thrift.TBinaryProtocol = try .init(t.allocator, &reply_itf, &config);
    defer response_inst.deinit();
    var response = response_inst.interface();

    var ident = try response.readMessageBegin(t.allocator);
    defer ident.deinit();
    try t.expectEqual(thrift.protocol.TMessageType.Reply, ident.msgType);
    var struct_ident = try response.readStructBegin(t.allocator);
    defer struct_ident.deinit();
    var field = try response.readFieldBegin(t.allocator);
    defer field.deinit();
    try t.expectEqual(@as(?i16, 0), field.id);

    // Nothing may follow the point where writing stopped.
    try t.expectEqual(reply.buffer.written().len, response_inst.reader.seek);
}

test "failing without a declared exception sends only an exception message" {
    var stub: UndeclaredFailureHandler = .{};
    var handler = oneway_test.OnewayServiceHandler.init(&stub);
    var processor = oneway_test.OnewayServiceProcessor{
        .allocator = t.allocator,
        .handler = &handler,
    };

    var reply: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer reply.deinit();

    var config = thrift.TConfiguration.default;
    var args = oneway_test.OnewayServicePingArgs{ .value = 1 };
    try processCall(&processor, "ping", .Call, &args, &reply, &config);

    var reply_itf = reply.interface();
    var response_inst: thrift.TBinaryProtocol = try .init(t.allocator, &reply_itf, &config);
    defer response_inst.deinit();
    var response = response_inst.interface();

    var ident = try response.readMessageBegin(t.allocator);
    defer ident.deinit();
    try t.expectEqual(thrift.protocol.TMessageType.Exception, ident.msgType);
    try t.expectEqual(@as(i32, 5), ident.sequenceNumber);
    var exception = try thrift.TApplicationException.readFromProtocol(t.allocator, &response);
    defer exception.deinit();
    try t.expectEqual(
        @as(i32, @backingInt(thrift.application_exception.TApplicationExcpetionType.InternalError)),
        exception.type,
    );
    try response.readMessageEnd();
    try t.expectEqual(reply.buffer.written().len, response_inst.reader.seek);
}

const UnknownThenSuccessHandler = struct {
    calls: usize = 0,

    pub fn blingity(_: *UnknownThenSuccessHandler) !constants_demo.YowzaBlingityResult {
        return .success({});
    }

    pub fn blangity(self: *UnknownThenSuccessHandler) !constants_demo.YowzaBlangityResult {
        self.calls += 1;
        return if (self.calls == 1) .fail(._unknown) else .success(7);
    }
};

test "a handler returning _unknown sends an exception message and keeps the connection" {
    var stub: UnknownThenSuccessHandler = .{};
    var handler = constants_demo.YowzaHandler.init(&stub);
    var processor = constants_demo.YowzaProcessor{
        .allocator = t.allocator,
        .handler = &handler,
    };

    var reply: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer reply.deinit();
    var config = thrift.TConfiguration.default;
    var args = constants_demo.YowzaBlangityArgs{};

    // TSimpleServer drops the connection when process fails, so neither call may fail.
    try processCall(&processor, "blangity", .Call, &args, &reply, &config);
    try processCall(&processor, "blangity", .Call, &args, &reply, &config);

    var reply_itf = reply.interface();
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &reply_itf, &config);
    defer in_inst.deinit();
    var in_prot = in_inst.interface();
    var requests: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer requests.deinit();
    var requests_itf = requests.interface();
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &requests_itf, &config);
    defer out_inst.deinit();
    var out_prot = out_inst.interface();
    var client = constants_demo.TYowzaClient.init(t.allocator, &in_prot, &out_prot);

    client.__sequence_number = 4; // processCall uses 5
    var failed = try client.blangity();
    defer failed.deinit();
    try t.expectEqual(
        @as(i32, @backingInt(thrift.application_exception.TApplicationExcpetionType.InternalError)),
        failed.err.TApplicationException.type,
    );

    client.__sequence_number = 4;
    var succeeded = try client.blangity();
    defer succeeded.deinit();
    try t.expectEqual(@as(i32, 7), try succeeded.get());
    try reply.expectFullyConsumed();
}

const CanceledHandler = struct {
    pub fn fire(_: *CanceledHandler, _: i32) !void {
        return error.Canceled;
    }

    pub fn ping(_: *CanceledHandler, _: i32) !oneway_test.OnewayServicePingResult {
        return error.Canceled;
    }
};

test "a canceled handler sends no reply and reports the cancellation" {
    var stub: CanceledHandler = .{};
    var handler = oneway_test.OnewayServiceHandler.init(&stub);
    var processor = oneway_test.OnewayServiceProcessor{
        .allocator = t.allocator,
        .handler = &handler,
    };

    var reply: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer reply.deinit();
    var config = thrift.TConfiguration.default;

    var ping_args = oneway_test.OnewayServicePingArgs{ .value = 1 };
    try t.expectError(error.Canceled, processCall(&processor, "ping", .Call, &ping_args, &reply, &config));
    var fire_args = oneway_test.OnewayServiceFireArgs{ .value = 1 };
    try t.expectError(error.Canceled, processCall(&processor, "fire", .OneWay, &fire_args, &reply, &config));
    try t.expectEqual(@as(usize, 0), reply.buffer.written().len);
}
