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
const mem = std.mem;
const net = std.Io.net;
const transport = @import("interface.zig");
const socketLib = @import("socket.zig");

const Allocator = mem.Allocator;
const TTransport = transport.TTransport;
const TServerTransport = transport.TServerTransport;
const TSocket = socketLib.TSocket;

pub const TServerSocket = struct {
    const Self = @This();

    io: std.Io,

    server: net.Server,

    pub const Options = struct {
        /// Lets a restarted server bind its port while connections of the previous one are still
        /// in TIME_WAIT; both have to set it. On POSIX systems Zig also sets SO_REUSEPORT, so a
        /// second server of the same user can then bind the port of a running one without an
        /// error, and the two may share the incoming connections.
        reuse_address: bool = false,
    };

    pub fn init(io: std.Io, address: net.IpAddress, options: Options) !Self {
        return .{
            .io = io,
            .server = try address.listen(io, .{ .reuse_address = options.reuse_address }),
        };
    }

    pub fn deinit(self: *Self) void {
        self.server.deinit(self.io);
    }

    pub fn open(self: *Self) !void {
        _ = self;
    }

    pub fn close(self: *Self) !void {
        _ = self;
    }

    pub fn listen(self: *Self) !void {
        _ = self;
    }

    pub fn accept(self: *Self, allocator: Allocator) !TTransport {
        var delay_ms: i64 = 10;
        while (true) {
            return self.acceptOne(allocator) catch |err| {
                switch (err) {
                    error.ConnectionAborted, error.BlockedByFirewall, error.ProtocolFailure => {
                        std.log.warn("accepting a connection failed: {s}", .{@errorName(err)});
                    },
                    error.ProcessFdQuotaExceeded,
                    error.SystemFdQuotaExceeded,
                    error.SystemResources,
                    error.OutOfMemory,
                    => {
                        std.log.warn("accepting a connection failed, retrying in {d} ms: {s}", .{ delay_ms, @errorName(err) });
                        // The connection may still be queued, so accept would fail again at once.
                        try self.io.sleep(.fromMilliseconds(delay_ms), .awake);
                        delay_ms = @min(delay_ms * 2, 1000);
                    },
                    else => return err,
                }
                continue;
            };
        }
    }

    fn acceptOne(self: *Self, allocator: Allocator) !TTransport {
        const conn = try self.server.accept(self.io);
        errdefer conn.close(self.io);

        const socket = try allocator.create(TSocket);
        errdefer allocator.destroy(socket);
        socket.* = try .initFromStream(allocator, self.io, conn);

        return socket.interface();
    }

    pub fn interface(self: *Self) TServerTransport {
        return TServerTransport.init(self);
    }
};

const testing = std.testing;

fn listenOnFreePort(options: TServerSocket.Options) !TServerSocket {
    return .init(testing.io, try net.IpAddress.parse("127.0.0.1", 0), options);
}

test "reuse_address allows a restart while an old connection is in TIME_WAIT" {
    const options: TServerSocket.Options = .{ .reuse_address = true };
    var first = try listenOnFreePort(options);
    const address = first.server.socket.address;
    {
        defer first.deinit();
        var client = try TSocket.initFromAddress(testing.allocator, testing.io, address);
        defer client.deinit();
        // Closed before the client, which leaves TIME_WAIT on the server's port.
        var connection = try first.accept(testing.allocator);
        connection.deinit();
        connection.destroy(testing.allocator);
    }

    var second = try TServerSocket.init(testing.io, address, options);
    second.deinit();
}

test "a second server cannot bind a port in use by default" {
    var first = try listenOnFreePort(.{});
    defer first.deinit();
    try testing.expectError(
        error.AddressInUse,
        TServerSocket.init(testing.io, first.server.socket.address, .{}),
    );
}

/// Fails a single allocation; std.testing.FailingAllocator fails all that follow as well.
const FailOnceAllocator = struct {
    child: Allocator,
    fail_index: usize,
    index: usize = 0,
    failed: bool = false,

    fn allocator(self: *FailOnceAllocator) Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }
    fn alloc(ctx: *anyopaque, len: usize, alignment: mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *FailOnceAllocator = @ptrCast(@alignCast(ctx));
        defer self.index += 1;
        if (self.index == self.fail_index) {
            self.failed = true;
            return null;
        }
        return self.child.rawAlloc(len, alignment, ret_addr);
    }
    fn resize(ctx: *anyopaque, memory: []u8, alignment: mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *FailOnceAllocator = @ptrCast(@alignCast(ctx));
        return self.child.rawResize(memory, alignment, new_len, ret_addr);
    }
    fn remap(ctx: *anyopaque, memory: []u8, alignment: mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *FailOnceAllocator = @ptrCast(@alignCast(ctx));
        return self.child.rawRemap(memory, alignment, new_len, ret_addr);
    }
    fn free(ctx: *anyopaque, memory: []u8, alignment: mem.Alignment, ret_addr: usize) void {
        const self: *FailOnceAllocator = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

test "accept drops a connection it cannot set up and waits for the next one" {
    var server = try listenOnFreePort(.{});
    defer server.deinit();
    const address = server.server.socket.address;
    const first = try address.connect(testing.io, .{ .mode = .stream });
    defer first.close(testing.io);
    const second = try address.connect(testing.io, .{ .mode = .stream });
    defer second.close(testing.io);

    // The second allocation, a buffer of the first connection, fails.
    var once: FailOnceAllocator = .{ .child = testing.allocator, .fail_index = 1 };
    var connection = try server.accept(once.allocator());
    defer {
        connection.deinit();
        connection.destroy(once.allocator());
    }
    try testing.expect(once.failed);

    var writer = second.writer(testing.io, &.{});
    try writer.interface.writeAll("x");
    try testing.expectEqual('x', try (try connection.reader()).takeByte());
}

test "close ends the connection and deinit stays safe" {
    var server = try listenOnFreePort(.{});
    defer server.deinit();
    var client = try TSocket.initFromAddress(testing.allocator, testing.io, server.server.socket.address);
    defer client.deinit();
    var connection = try server.accept(testing.allocator);
    defer {
        connection.deinit();
        connection.destroy(testing.allocator);
    }

    try testing.expect(try client.isOpen());
    try client.close();
    try testing.expect(!try client.isOpen());
    try testing.expectError(error.TransportClosed, client.open());
    try client.close(); // closing twice is fine

    // The peer sees the end of the stream, and a protocol that still holds the reader does too.
    try testing.expectError(error.EndOfStream, (try connection.reader()).takeByte());
    try testing.expectError(error.EndOfStream, (try client.reader()).takeByte());
}

test "a client socket that cannot be set up closes its connection" {
    var server = try listenOnFreePort(.{});
    defer server.deinit();
    for (0..2) |fail_index| {
        var failing = testing.FailingAllocator.init(testing.allocator, .{ .fail_index = fail_index });
        try testing.expectError(
            error.OutOfMemory,
            TSocket.initFromAddress(failing.allocator(), testing.io, server.server.socket.address),
        );
        var connection = try server.accept(testing.allocator);
        defer {
            connection.deinit();
            connection.destroy(testing.allocator);
        }
        try testing.expectError(error.EndOfStream, (try connection.reader()).takeByte());
    }
}
