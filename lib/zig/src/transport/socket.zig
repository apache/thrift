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

const Allocator = mem.Allocator;
const TTransport = transport.TTransport;

pub const TSocket = struct {
    const Self = @This();

    allocator: Allocator,
    io: std.Io,

    stream: net.Stream,
    closed: bool = false,

    readBuffer: []u8,
    _reader: net.Stream.Reader,
    writeBuffer: []u8,
    _writer: net.Stream.Writer,

    pub fn initFromStream(allocator: Allocator, io: std.Io, stream: net.Stream) !Self {
        const readBuffer = try allocator.alloc(u8, 1000);
        errdefer allocator.free(readBuffer);
        const writeBuffer = try allocator.alloc(u8, 1000);
        errdefer allocator.free(writeBuffer);

        return .{
            .allocator = allocator,
            .io = io,
            .stream = stream,
            .readBuffer = readBuffer,
            ._reader = stream.reader(io, readBuffer),
            .writeBuffer = writeBuffer,
            ._writer = stream.writer(io, writeBuffer),
        };
    }

    pub fn initFromAddress(allocator: Allocator, io: std.Io, address: net.IpAddress) !Self {
        const stream = try address.connect(io, .{ .mode = .stream });
        errdefer stream.close(io);
        return try initFromStream(allocator, io, stream);
    }

    pub fn deinit(self: *Self) void {
        self.shutdown();
        self.stream.close(self.io);
        self.allocator.free(self.readBuffer);
        self.allocator.free(self.writeBuffer);
    }

    pub fn destroy(self: *Self, a: Allocator) void {
        a.destroy(self);
    }

    /// The socket is connected from the start, and a closed one cannot be opened again.
    pub fn open(self: *Self) !void {
        if (self.closed) return error.TransportClosed;
    }

    /// Ends the connection and drops data that was not flushed. The descriptor is only released by
    /// `deinit`: protocols may still hold the reader and writer, which must not end up using a
    /// descriptor that belongs to another connection by then.
    pub fn close(self: *Self) !void {
        self.shutdown();
    }

    fn shutdown(self: *Self) void {
        if (self.closed) return;
        self.closed = true;
        // Leave a pending cancellation to the caller's next operation, which can report it.
        const protection = self.io.swapCancelProtection(.blocked);
        defer _ = self.io.swapCancelProtection(protection);
        // This fails if the peer already ended the connection, which is fine.
        self.stream.shutdown(self.io, .both) catch {};
    }

    /// Returns whether `close` has not been called yet. The peer may have ended the connection.
    pub fn isOpen(self: *Self) !bool {
        return !self.closed;
    }

    pub fn reader(self: *Self) !*std.Io.Reader {
        return &self._reader.interface;
    }

    pub fn writer(self: *Self) !*std.Io.Writer {
        return &self._writer.interface;
    }

    pub fn flush(self: *Self) !void {
        try self._writer.interface.flush();
    }

    pub fn remainingReadBytes(self: *Self) !?u64 {
        _ = self;
        return null;
    }

    pub fn wasCanceled(self: *Self) bool {
        if (self._reader.err) |err| if (err == error.Canceled) return true;
        if (self._writer.err) |err| if (err == error.Canceled) return true;
        return false;
    }

    pub fn interface(self: *Self) TTransport {
        return TTransport.init(self);
    }
};
