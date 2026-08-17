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

const t = std.testing;

const StubHandler = struct {
    fail_fire: bool = false,
    last_fire: ?i32 = null,

    pub fn fire(self: *StubHandler, value: i32) !void {
        self.last_fire = value;
        if (self.fail_fire) return error.FireFailed;
    }

    pub fn ping(_: *StubHandler, value: i32) !oneway_test.OnewayServicePingResult {
        return .success(value);
    }
};

fn writeFire(prot: *thrift.TBinaryProtocol, value: i32, sequenceNumber: i32) !void {
    var out = prot.interface();
    try out.writeMessageBegin(.{
        .allocator = undefined,
        .name = "fire",
        .msgType = .OneWay,
        .sequenceNumber = sequenceNumber,
    });
    var args = oneway_test.OnewayServiceFireArgs{ .value = value };
    try args.writeToProtocol(&out);
    try out.writeMessageEnd();
    try out.flush();
}

test "successful oneway handler writes no reply" {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();

    var config = thrift.TConfiguration.default;
    var write_prot: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer write_prot.deinit();
    try writeFire(&write_prot, 7, 1);
    const request_len = transport.buffer.written().len;

    var stub: StubHandler = .{};
    var handler = oneway_test.OnewayServiceHandler.init(&stub);
    var processor = oneway_test.OnewayServiceProcessor{
        .allocator = t.allocator,
        .handler = &handler,
    };

    var read_prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer read_prot_inst.deinit();
    var read_prot = read_prot_inst.interface();
    var write_prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer write_prot_inst.deinit();
    var out_prot = write_prot_inst.interface();

    try processor.process(&read_prot, &out_prot);
    try t.expectEqual(@as(?i32, 7), stub.last_fire);
    try t.expectEqual(request_len, transport.buffer.written().len);
}

test "failing oneway handler writes no reply" {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();

    var config = thrift.TConfiguration.default;
    var write_prot: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer write_prot.deinit();
    try writeFire(&write_prot, 3, 2);
    const request_len = transport.buffer.written().len;

    var stub: StubHandler = .{ .fail_fire = true };
    var handler = oneway_test.OnewayServiceHandler.init(&stub);
    var processor = oneway_test.OnewayServiceProcessor{
        .allocator = t.allocator,
        .handler = &handler,
    };

    var read_prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer read_prot_inst.deinit();
    var read_prot = read_prot_inst.interface();
    var write_prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer write_prot_inst.deinit();
    var out_prot = write_prot_inst.interface();

    try processor.process(&read_prot, &out_prot);
    try t.expectEqual(@as(?i32, 3), stub.last_fire);
    try t.expectEqual(request_len, transport.buffer.written().len);
}

test "malformed oneway args fail with InboundReadFailed and write no reply" {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();

    var config = thrift.TConfiguration.default;
    var write_prot: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer write_prot.deinit();

    try write_prot.writeMessageBegin(.{
        .allocator = undefined,
        .name = "fire",
        .msgType = .OneWay,
        .sequenceNumber = 3,
    });
    try write_prot.writeStructBegin(.{
        .allocator = undefined,
        .name = "",
    });
    try write_prot.writeFieldBegin(.{
        .allocator = undefined,
        .name = "value",
        .fieldType = .I32,
        .id = 1,
    });
    // Truncated i32 payload so argument decoding fails.
    try write_prot.writeByte(0x00);
    try write_prot.writeFieldEnd();
    try write_prot.writeFieldStop();
    try write_prot.writeStructEnd();
    try write_prot.writeMessageEnd();
    try write_prot.flush();

    const request_len = transport.buffer.written().len;

    var stub: StubHandler = .{};
    var handler = oneway_test.OnewayServiceHandler.init(&stub);
    var processor = oneway_test.OnewayServiceProcessor{
        .allocator = t.allocator,
        .handler = &handler,
    };

    var read_prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer read_prot_inst.deinit();
    var read_prot = read_prot_inst.interface();
    var write_prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer write_prot_inst.deinit();
    var out_prot = write_prot_inst.interface();

    try t.expectError(thrift.server.InboundReadFailed.InboundReadFailed, processor.process(&read_prot, &out_prot));
    try t.expectEqual(request_len, transport.buffer.written().len);
}

test "failing ping handler still writes an exception reply" {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();

    var config = thrift.TConfiguration.default;
    var write_prot: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer write_prot.deinit();

    try write_prot.writeMessageBegin(.{
        .allocator = undefined,
        .name = "ping",
        .msgType = .Call,
        .sequenceNumber = 4,
    });
    var ping_out = write_prot.interface();
    var args = oneway_test.OnewayServicePingArgs{ .value = 1 };
    try args.writeToProtocol(&ping_out);
    try ping_out.writeMessageEnd();
    try ping_out.flush();
    const request_len = transport.buffer.written().len;

    const FailingPing = struct {
        pub fn fire(_: *@This(), _: i32) !void {}
        pub fn ping(_: *@This(), _: i32) !oneway_test.OnewayServicePingResult {
            return error.PingFailed;
        }
    };
    var stub: FailingPing = .{};
    var handler = oneway_test.OnewayServiceHandler.init(&stub);
    var processor = oneway_test.OnewayServiceProcessor{
        .allocator = t.allocator,
        .handler = &handler,
    };

    var read_prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer read_prot_inst.deinit();
    var read_prot = read_prot_inst.interface();
    var write_prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer write_prot_inst.deinit();
    var out_prot = write_prot_inst.interface();

    try processor.process(&read_prot, &out_prot);
    try t.expect(transport.buffer.written().len > request_len);

    const response_reader = try transport.reader();
    response_reader.seek = request_len;
    var response_prot_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer response_prot_inst.deinit();
    var response_prot = response_prot_inst.interface();
    var response_ident = try response_prot.readMessageBegin(t.allocator);
    defer response_ident.deinit();
    try t.expect(response_ident.msgType == .Exception);
}
