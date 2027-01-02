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
const root = @import("../root.zig");
const protocolMod = @import("../protocol/mod.zig");
const processorMod = @import("../processor/mod.zig");

const Allocator = std.mem.Allocator;
const TServerTransport = root.TServerTransport;
const TTransportFactory = root.TTransportFactory;
const TProcessor = processorMod.TProcessor;
const TProtocolFactory = protocolMod.TProtocolFactory;

pub const TSimpleServer = struct {
    const Self = @This();

    allocator: Allocator,

    serverTransport: *TServerTransport,
    processor: *TProcessor,
    protocolFactory: *TProtocolFactory,
    transportFactory: ?*TTransportFactory,

    pub fn init(
        allocator: Allocator,
        serverTransport: *TServerTransport,
        processor: *TProcessor,
        protocolFactory: *TProtocolFactory,
        transportFactory: ?*TTransportFactory,
    ) Self {
        return .{
            .allocator = allocator,
            .serverTransport = serverTransport,
            .processor = processor,
            .protocolFactory = protocolFactory,
            .transportFactory = transportFactory,
        };
    }

    pub fn serve(self: *Self) !void {
        try self.serverTransport.listen();

        while (true) {
            var client = try self.serverTransport.accept(self.allocator);
            defer {
                client.deinit();
                client.destroy(self.allocator);
            }

            self.serveClient(&client) catch |err| {
                if (err == error.Canceled or client.wasCanceled()) return error.Canceled;
                std.log.warn("setting up a connection failed: {s}", .{@errorName(err)});
            };
        }
    }

    fn serveClient(self: *Self, client: *root.TTransport) !void {
        if (self.transportFactory) |factory| {
            client.* = try factory.getTransport(self.allocator, client);
        }

        var protocol = try self.protocolFactory.getProtocol(self.allocator, client);
        defer {
            protocol.deinit();
            protocol.destroy(self.allocator);
        }

        while (true) {
            self.processor.process(&protocol, &protocol) catch |err| {
                // A cancellation is delivered once, so accept would not see one that ended a read.
                if (err == error.Canceled or client.wasCanceled()) return error.Canceled;
                return;
            };
        }
    }
};

const testing = std.testing;
const net = std.Io.net;
const transportMod = @import("../transport/mod.zig");
const TConfiguration = @import("../lib/configuration.zig").TConfiguration;

/// Answers every byte with the same byte. The byte 'c' stands for a handler that was canceled.
const EchoProcessor = struct {
    pub fn process(_: *EchoProcessor, in: *protocolMod.TProtocol, out: *protocolMod.TProtocol) !void {
        const byte = try in.readByte();
        if (byte == 'c') return error.Canceled;
        try out.writeByte(byte);
        try out.flush();
    }
};

/// Fails for the first connection only.
const FailOnceProtocolFactory = struct {
    inner: protocolMod.TBinaryProtocolFactory,
    failed: bool = false,

    pub fn deinit(_: *FailOnceProtocolFactory) void {}
    pub fn destroy(_: *FailOnceProtocolFactory, _: Allocator) void {}
    pub fn getProtocol(self: *FailOnceProtocolFactory, allocator: Allocator, transport: *root.TTransport) anyerror!protocolMod.TProtocol {
        if (!self.failed) {
            self.failed = true;
            return error.SetupFailed;
        }
        return self.inner.getProtocol(allocator, transport);
    }
};

const FailOnceTransportFactory = struct {
    failed: bool = false,

    pub fn deinit(_: *FailOnceTransportFactory) void {}
    pub fn destroy(_: *FailOnceTransportFactory, _: Allocator) void {}
    pub fn getTransport(self: *FailOnceTransportFactory, _: Allocator, transport: *root.TTransport) anyerror!root.TTransport {
        if (!self.failed) {
            self.failed = true;
            return error.SetupFailed;
        }
        return transport.*;
    }
};

const TestServer = struct {
    config: TConfiguration = .default,
    socket: transportMod.TServerSocket,
    socket_itf: TServerTransport = undefined,
    processor: EchoProcessor = .{},
    processor_itf: TProcessor = undefined,
    server: TSimpleServer = undefined,
    future: std.Io.Future(anyerror!void) = undefined,

    fn start(self: *TestServer, protocol_factory: *TProtocolFactory, transport_factory: ?*TTransportFactory) !void {
        self.* = .{ .socket = try .init(testing.io, try net.IpAddress.parse("127.0.0.1", 0), .{}) };
        errdefer self.socket.deinit();
        self.socket_itf = self.socket.interface();
        self.processor_itf = TProcessor.init(&self.processor);
        self.server = .init(testing.allocator, &self.socket_itf, &self.processor_itf, protocol_factory, transport_factory);
        self.future = try testing.io.concurrent(run, .{&self.server});
    }

    fn run(server: *TSimpleServer) anyerror!void {
        return server.serve();
    }

    fn connect(self: *TestServer) !net.Stream {
        return self.socket.server.socket.address.connect(testing.io, .{ .mode = .stream });
    }

    fn expectCanceled(self: *TestServer) !void {
        defer self.socket.deinit();
        try testing.expectError(error.Canceled, self.future.cancel(testing.io));
    }
};

fn send(stream: net.Stream, bytes: []const u8) !void {
    var writer = stream.writer(testing.io, &.{});
    try writer.interface.writeAll(bytes);
}

fn expectReceived(stream: net.Stream, comptime expected: []const u8) !void {
    var buffer: [16]u8 = undefined;
    var reader = stream.reader(testing.io, &buffer);
    try testing.expectEqualStrings(expected, try reader.interface.take(expected.len));
}

fn expectClosed(stream: net.Stream) !void {
    var buffer: [16]u8 = undefined;
    var reader = stream.reader(testing.io, &buffer);
    try testing.expectError(error.EndOfStream, reader.interface.takeByte());
}

test "canceling the server returns while a client is connected" {
    const config: TConfiguration = .default;
    var protocols = protocolMod.TBinaryProtocolFactory.init(&config);
    var protocols_itf = protocols.interface();
    var server: TestServer = undefined;
    try server.start(&protocols_itf, null);

    const client = try server.connect();
    defer client.close(testing.io);
    try send(client, "a");
    try expectReceived(client, "a"); // the server is now waiting for the next request
    try server.expectCanceled();
}

test "canceling the server returns while a framed client is connected" {
    const config: TConfiguration = .default;
    var protocols = protocolMod.TBinaryProtocolFactory.init(&config);
    var protocols_itf = protocols.interface();
    var transports = transportMod.TFramedTransportFactory.init(&config);
    var transports_itf = transports.interface();
    var server: TestServer = undefined;
    try server.start(&protocols_itf, &transports_itf);

    const client = try server.connect();
    defer client.close(testing.io);
    try send(client, "\x00\x00\x00\x01a");
    try expectReceived(client, "\x00\x00\x00\x01a");
    try server.expectCanceled();
}

test "canceling the server returns without a client" {
    const config: TConfiguration = .default;
    var protocols = protocolMod.TBinaryProtocolFactory.init(&config);
    var protocols_itf = protocols.interface();
    var server: TestServer = undefined;
    try server.start(&protocols_itf, null);
    try server.expectCanceled();
}

test "a canceled handler stops the server" {
    const config: TConfiguration = .default;
    var protocols = protocolMod.TBinaryProtocolFactory.init(&config);
    var protocols_itf = protocols.interface();
    var server: TestServer = undefined;
    try server.start(&protocols_itf, null);

    const client = try server.connect();
    defer client.close(testing.io);
    try send(client, "c");
    defer server.socket.deinit();
    try testing.expectError(error.Canceled, server.future.await(testing.io));
}

test "a failed protocol setup only affects its own connection" {
    const config: TConfiguration = .default;
    var protocols: FailOnceProtocolFactory = .{ .inner = .init(&config) };
    var protocols_itf = TProtocolFactory.init(&protocols);
    var server: TestServer = undefined;
    try server.start(&protocols_itf, null);

    const first = try server.connect();
    defer first.close(testing.io);
    try expectClosed(first);
    const second = try server.connect();
    defer second.close(testing.io);
    try send(second, "a");
    try expectReceived(second, "a");
    try server.expectCanceled();
}

test "a failed transport setup only affects its own connection" {
    const config: TConfiguration = .default;
    var protocols = protocolMod.TBinaryProtocolFactory.init(&config);
    var protocols_itf = protocols.interface();
    var transports: FailOnceTransportFactory = .{};
    var transports_itf = TTransportFactory.init(&transports);
    var server: TestServer = undefined;
    try server.start(&protocols_itf, &transports_itf);

    const first = try server.connect();
    defer first.close(testing.io);
    try expectClosed(first);
    const second = try server.connect();
    defer second.close(testing.io);
    try send(second, "a");
    try expectReceived(second, "a");
    try server.expectCanceled();
}
