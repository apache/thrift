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
const transport = @import("interface.zig");
const TConfiguration = @import("../lib/configuration.zig").TConfiguration;

const Allocator = mem.Allocator;
const TTransport = transport.TTransport;
const TTransportFactory = transport.TTransportFactory;

pub const DEFAULT_READER_BUFFER_SIZE: usize = 512;

/// Maximum frame payload size after applying both limits.
/// `maxFrameSize` counts payload only; `maxMessageSize` counts payload plus the 4-byte header.
fn effectiveMaxFramePayload(config: *const TConfiguration) i32 {
    return @min(config.maxFrameSize, config.maxMessageSize - 4);
}

pub const FramedTransportError = error{
    NegativeFrameSize,
    OversizedFrame,
    PartialFrameHeader,
};

// This transport owns the underlying transport interface, i.e. manages it's
// lifecycle
pub const TFramedTransport = struct {
    const Self = @This();

    allocator: Allocator,
    underlying: TTransport,
    config: *const TConfiguration,

    underlyingReader: *std.Io.Reader,
    underlyingWriter: *std.Io.Writer,

    readBuffer: []u8,
    frameBuffer: []u8,
    framePos: usize,
    frameLen: usize,

    writeBuffer: std.Io.Writer.Allocating,
    _reader: std.Io.Reader,

    const readerVtable: std.Io.Reader.VTable = .{
        .stream = readerStream,
        .discard = readerDiscard,
    };

    pub fn init(allocator: Allocator, underlying: TTransport, config: *const TConfiguration) !Self {
        const readBuffer = try allocator.alloc(u8, DEFAULT_READER_BUFFER_SIZE);
        errdefer allocator.free(readBuffer);
        return initWithBuffer(allocator, underlying, config, readBuffer);
    }

    /// Does not allocate. Takes ownership of `readBuffer` unless it fails.
    fn initWithBuffer(allocator: Allocator, underlying: TTransport, config: *const TConfiguration, readBuffer: []u8) !Self {
        var self: Self = .{
            .allocator = allocator,
            .underlying = underlying,
            .config = config,
            .underlyingReader = undefined,
            .underlyingWriter = undefined,
            .readBuffer = readBuffer,
            .frameBuffer = &.{},
            .framePos = 0,
            .frameLen = 0,
            .writeBuffer = .init(allocator),
            ._reader = .{
                .vtable = &readerVtable,
                .buffer = readBuffer,
                .seek = 0,
                .end = 0,
            },
        };

        self.underlyingReader = try self.underlying.reader();
        self.underlyingWriter = try self.underlying.writer();
        return self;
    }

    pub fn deinit(self: *Self) void {
        self.writeBuffer.deinit();
        self.allocator.free(self.readBuffer);
        self.allocator.free(self.frameBuffer);
        self.underlying.deinit();
    }

    pub fn destroy(self: *Self, a: Allocator) void {
        self.underlying.destroy(a);
        a.destroy(self);
    }

    pub fn open(self: *Self) !void {
        return self.underlying.open();
    }

    /// Drops data that was not flushed: it can be a message that was not written completely, which
    /// the peer must not receive as a frame.
    pub fn close(self: *Self) !void {
        self.writeBuffer.clearRetainingCapacity();
        try self.underlying.close();
    }

    pub fn isOpen(self: *Self) !bool {
        return self.underlying.isOpen();
    }

    pub fn reader(self: *Self) !*std.Io.Reader {
        return &self._reader;
    }

    pub fn writer(self: *Self) !*std.Io.Writer {
        return &self.writeBuffer.writer;
    }

    pub fn remainingReadBytes(self: *Self) !?u64 {
        const in_reader_buf = if (self._reader.end > self._reader.seek)
            self._reader.end - self._reader.seek
        else
            @as(usize, 0);
        if (self.frameLen > 0) {
            return @as(u64, self.frameLen - self.framePos) + @as(u64, in_reader_buf);
        }
        if (in_reader_buf > 0) return in_reader_buf;
        return null;
    }

    pub fn wasCanceled(self: *Self) bool {
        return self.underlying.wasCanceled();
    }

    pub fn flush(self: *Self) !void {
        // Drop the buffered frame even when the write fails so a later flush
        // cannot send leftover bytes from the failed attempt.
        defer self.writeBuffer.clearRetainingCapacity();

        const payload = self.writeBuffer.written();
        const max_payload = effectiveMaxFramePayload(self.config);
        if (payload.len > @as(usize, @intCast(max_payload))) return FramedTransportError.OversizedFrame;
        const frame_size = std.math.cast(i32, payload.len) orelse return FramedTransportError.OversizedFrame;

        // Without a payload there is no message, and the peer should not see an empty frame.
        if (payload.len > 0) {
            var header: [4]u8 = undefined;
            std.mem.writeInt(i32, &header, frame_size, .big);
            try self.underlyingWriter.writeAll(&header);
            try self.underlyingWriter.writeAll(payload);
        }
        try self.underlyingWriter.flush();
    }

    pub fn interface(self: *Self) TTransport {
        return TTransport.init(self);
    }

    fn readFrame(self: *Self) !void {
        self.framePos = 0;
        self.frameLen = 0;

        const frameSize = self.underlyingReader.takeInt(i32, .big) catch |err| switch (err) {
            error.EndOfStream => return err,
            else => return FramedTransportError.PartialFrameHeader,
        };

        if (frameSize < 0) return FramedTransportError.NegativeFrameSize;
        const frameSizeU: usize = @intCast(frameSize);
        if (frameSize > effectiveMaxFramePayload(self.config)) return FramedTransportError.OversizedFrame;

        if (self.frameBuffer.len < frameSizeU) {
            self.frameBuffer = try self.allocator.realloc(self.frameBuffer, frameSizeU);
        }

        if (frameSizeU > 0) {
            try self.underlyingReader.readSliceAll(self.frameBuffer[0..frameSizeU]);
        }
        self.frameLen = frameSizeU;
    }

    fn streamFromFrame(self: *Self, w: *std.Io.Writer, limit: std.Io.Limit) std.Io.Reader.StreamError!usize {
        const avail = self.frameLen - self.framePos;
        if (avail == 0) return 0;

        var frameReader: std.Io.Reader = .fixed(self.frameBuffer[self.framePos..self.frameLen]);
        return frameReader.stream(w, limit);
    }

    fn readerStream(r: *std.Io.Reader, w: *std.Io.Writer, limit: std.Io.Limit) std.Io.Reader.StreamError!usize {
        const self: *Self = @fieldParentPtr("_reader", r);

        if (self.framePos < self.frameLen) {
            const n = try self.streamFromFrame(w, limit);
            self.framePos += n;
            return n;
        }

        self.readFrame() catch |err| switch (err) {
            error.EndOfStream => return error.EndOfStream,
            else => return error.ReadFailed,
        };

        if (self.frameLen == 0) return 0;

        const n = try self.streamFromFrame(w, limit);
        self.framePos += n;
        return n;
    }

    fn readerDiscard(r: *std.Io.Reader, limit: std.Io.Limit) std.Io.Reader.Error!usize {
        const self: *Self = @fieldParentPtr("_reader", r);

        if (self.framePos < self.frameLen) {
            const avail = self.frameLen - self.framePos;
            const n = @min(avail, limit.toInt() orelse avail);
            self.framePos += n;
            return n;
        }

        self.readFrame() catch |err| switch (err) {
            error.EndOfStream => return error.EndOfStream,
            else => return error.ReadFailed,
        };

        if (self.frameLen == 0) return 0;

        const avail = self.frameLen - self.framePos;
        const n = @min(avail, limit.toInt() orelse avail);
        self.framePos += n;
        return n;
    }
};

pub const TFramedTransportFactory = struct {
    const Self = @This();

    inner: ?*TTransportFactory = null,
    config: *const TConfiguration,

    pub fn init(config: *const TConfiguration) Self {
        return .{ .config = config };
    }

    pub fn initChained(inner: *TTransportFactory, config: *const TConfiguration) Self {
        return .{ .inner = inner, .config = config };
    }

    pub fn deinit(_: *Self) void {}

    pub fn destroy(self: *Self, a: Allocator) void {
        a.destroy(self);
    }

    pub fn getTransport(self: *Self, allocator: Allocator, base: *TTransport) !TTransport {
        // Allocate before calling the inner factory: its transport cannot be freed on failure
        // without also freeing `base`, which still belongs to the caller then.
        const framed = try allocator.create(TFramedTransport);
        errdefer allocator.destroy(framed);
        const readBuffer = try allocator.alloc(u8, DEFAULT_READER_BUFFER_SIZE);
        errdefer allocator.free(readBuffer);

        const underlying = if (self.inner) |factory|
            try factory.getTransport(allocator, base)
        else
            base.*;
        framed.* = try .initWithBuffer(allocator, underlying, self.config, readBuffer);
        return framed.interface();
    }

    pub fn interface(self: *Self) TTransportFactory {
        return TTransportFactory.init(self);
    }
};

const t = std.testing;
const TTestingMemoryTransport = @import("../testing/memory_transport.zig").TTestingMemoryTransport;

test "framed transport round trip" {
    var config = TConfiguration.default;

    const memory = try t.allocator.create(TTestingMemoryTransport);
    memory.* = try TTestingMemoryTransport.init(t.allocator, t.io);

    var base = memory.interface();

    var factory = TFramedTransportFactory.init(&config);
    var framedHandle = try factory.getTransport(t.allocator, &base);
    defer {
        framedHandle.deinit();
        framedHandle.destroy(t.allocator);
    }

    const payload = "hello framed thrift";
    {
        const writer = try framedHandle.writer();
        try writer.writeAll(payload);
        try framedHandle.flush();
    }
    // Memory transport snapshots written bytes in reader(); refresh after flush.
    _ = try memory.reader();

    var out: [64]u8 = undefined;
    const reader = try framedHandle.reader();
    const n = try reader.readSliceShort(&out);
    try t.expectEqual(@as(usize, payload.len), n);
    try t.expectEqualStrings(payload, out[0..n]);
}

test "remainingReadBytes counts current frame payload" {
    var config = TConfiguration.default;

    const memory = try t.allocator.create(TTestingMemoryTransport);
    memory.* = try TTestingMemoryTransport.init(t.allocator, t.io);

    var base = memory.interface();
    var factory = TFramedTransportFactory.init(&config);
    var framedHandle = try factory.getTransport(t.allocator, &base);
    defer {
        framedHandle.deinit();
        framedHandle.destroy(t.allocator);
    }

    const payload = "0123456789";
    const writer = try framedHandle.writer();
    try writer.writeAll(payload);
    try framedHandle.flush();
    // Memory transport snapshots written bytes in reader(); refresh after flush.
    _ = try memory.reader();

    try t.expectEqual(@as(?u64, null), try framedHandle.remainingReadBytes());

    const reader = try framedHandle.reader();
    _ = try reader.take(3);
    try t.expectEqual(@as(?u64, 7), try framedHandle.remainingReadBytes());
}

test "framed transport rejects oversized write buffer on flush" {
    var config = TConfiguration.default;
    config.maxFrameSize = 8;

    const memory = try t.allocator.create(TTestingMemoryTransport);
    memory.* = try TTestingMemoryTransport.init(t.allocator, t.io);

    var base = memory.interface();

    var factory = TFramedTransportFactory.init(&config);
    var framedHandle = try factory.getTransport(t.allocator, &base);
    defer {
        framedHandle.deinit();
        framedHandle.destroy(t.allocator);
    }

    const writer = try framedHandle.writer();
    try writer.writeAll("0123456789");
    try t.expectError(FramedTransportError.OversizedFrame, framedHandle.flush());
}

test "framed transport clears write buffer after oversized flush" {
    var config = TConfiguration.default;
    config.maxFrameSize = 8;

    const memory = try t.allocator.create(TTestingMemoryTransport);
    memory.* = try TTestingMemoryTransport.init(t.allocator, t.io);

    var base = memory.interface();

    var factory = TFramedTransportFactory.init(&config);
    var framedHandle = try factory.getTransport(t.allocator, &base);
    defer {
        framedHandle.deinit();
        framedHandle.destroy(t.allocator);
    }

    const writer = try framedHandle.writer();
    try writer.writeAll("0123456789");
    try t.expectError(FramedTransportError.OversizedFrame, framedHandle.flush());

    try writer.writeAll("abcd");
    try framedHandle.flush();
    _ = try memory.reader();

    var out: [16]u8 = undefined;
    const reader = try framedHandle.reader();
    const n = try reader.readSliceShort(&out);
    try t.expectEqualStrings("abcd", out[0..n]);
}

test "framed transport clears write buffer after underlying write failure" {
    const FailingInner = struct {
        fail_writes: bool,
        reader_state: std.Io.Reader,
        writer_state: std.Io.Writer,
        write_buf: [64]u8,
        written_len: usize,

        pub fn deinit(self: *@This()) void {
            _ = self;
        }
        pub fn destroy(self: *@This(), a: Allocator) void {
            a.destroy(self);
        }
        pub fn open(self: *@This()) !void {
            _ = self;
        }
        pub fn close(self: *@This()) !void {
            _ = self;
        }
        pub fn isOpen(self: *@This()) !bool {
            _ = self;
            return true;
        }
        pub fn reader(self: *@This()) !*std.Io.Reader {
            self.reader_state = .fixed(self.write_buf[0..self.written_len]);
            return &self.reader_state;
        }
        pub fn writer(self: *@This()) !*std.Io.Writer {
            return &self.writer_state;
        }
        pub fn flush(self: *@This()) !void {
            if (self.fail_writes) return error.WriteFailed;
        }
        pub fn wasCanceled(_: *@This()) bool {
            return false;
        }
        pub fn remainingReadBytes(self: *@This()) !?u64 {
            _ = self;
            return null;
        }

        fn drain(w: *std.Io.Writer, data: []const []const u8, splat: usize) std.Io.Writer.Error!usize {
            const self: *@This() = @alignCast(@fieldParentPtr("writer_state", w));
            if (self.fail_writes) return error.WriteFailed;
            var written: usize = 0;
            for (data) |chunk| {
                if (self.written_len + chunk.len > self.write_buf.len) return error.WriteFailed;
                @memcpy(self.write_buf[self.written_len..][0..chunk.len], chunk);
                self.written_len += chunk.len;
                written += chunk.len;
            }
            _ = splat;
            return written;
        }
    };

    var config = TConfiguration.default;
    const inner = try t.allocator.create(FailingInner);
    inner.* = .{
        .fail_writes = true,
        .reader_state = .fixed(&.{}),
        .writer_state = undefined,
        .write_buf = undefined,
        .written_len = 0,
    };
    inner.writer_state = .{
        .vtable = &.{ .drain = FailingInner.drain },
        .buffer = &.{},
    };
    var inner_itf = TTransport.init(inner);

    var factory = TFramedTransportFactory.init(&config);
    var framedHandle = try factory.getTransport(t.allocator, &inner_itf);
    defer {
        framedHandle.deinit();
        framedHandle.destroy(t.allocator);
    }

    const writer = try framedHandle.writer();
    try writer.writeAll("old");
    try t.expectError(error.WriteFailed, framedHandle.flush());

    inner.fail_writes = false;
    try writer.writeAll("new");
    try framedHandle.flush();
    _ = try inner.reader();

    var out: [16]u8 = undefined;
    const reader = try framedHandle.reader();
    const n = try reader.readSliceShort(&out);
    try t.expectEqualStrings("new", out[0..n]);
}

test "framed transport rejects negative frame size" {
    var config = TConfiguration.default;

    const memory = try t.allocator.create(TTestingMemoryTransport);
    memory.* = try TTestingMemoryTransport.init(t.allocator, t.io);

    var header: [4]u8 = undefined;
    std.mem.writeInt(i32, &header, -1, .big);

    const writer = try memory.writer();
    try writer.writeAll(&header);
    try writer.flush();

    var base = memory.interface();
    var factory = TFramedTransportFactory.init(&config);
    var framed = try factory.getTransport(t.allocator, &base);
    defer {
        framed.deinit();
        framed.destroy(t.allocator);
    }

    const reader = try framed.reader();
    var buf: [1]u8 = undefined;
    try t.expectError(error.ReadFailed, reader.readSliceShort(&buf));
}

test "framed transport rejects frame exceeding max message size" {
    var config = TConfiguration.default;
    config.maxMessageSize = 10;
    config.maxFrameSize = 100;

    const memory = try t.allocator.create(TTestingMemoryTransport);
    memory.* = try TTestingMemoryTransport.init(t.allocator, t.io);

    // 8-byte payload -> message size 12 exceeds maxMessageSize of 10
    var header: [4]u8 = undefined;
    std.mem.writeInt(i32, &header, 8, .big);
    const writer = try memory.writer();
    try writer.writeAll(&header);
    try writer.writeAll("01234567");
    try writer.flush();

    var base = memory.interface();
    var factory = TFramedTransportFactory.init(&config);
    var framed = try factory.getTransport(t.allocator, &base);
    defer {
        framed.deinit();
        framed.destroy(t.allocator);
    }

    const reader = try framed.reader();
    var buf: [1]u8 = undefined;
    try t.expectError(error.ReadFailed, reader.readSliceShort(&buf));
}

test "effectiveMaxFramePayload uses the tighter limit" {
    var config = TConfiguration.default;
    try t.expectEqual(@min(TConfiguration.default.maxFrameSize, TConfiguration.default.maxMessageSize - 4), effectiveMaxFramePayload(&config));

    config.maxMessageSize = 10;
    config.maxFrameSize = 100;
    try t.expectEqual(@as(i32, 6), effectiveMaxFramePayload(&config));

    config.maxMessageSize = 100 * 1024 * 1024;
    config.maxFrameSize = 8;
    try t.expectEqual(@as(i32, 8), effectiveMaxFramePayload(&config));
}

test "destroy through TTransport vtable runs concrete destroy" {
    var inner_destroyed = false;

    const Inner = struct {
        destroyed_flag: *bool,
        reader_state: std.Io.Reader,
        writer_state: std.Io.Writer,
        write_buf: [64]u8,
        pub fn deinit(self: *@This()) void {
            _ = self;
        }
        pub fn destroy(self: *@This(), a: Allocator) void {
            self.destroyed_flag.* = true;
            a.destroy(self);
        }
        pub fn open(self: *@This()) !void {
            _ = self;
        }
        pub fn close(self: *@This()) !void {
            _ = self;
        }
        pub fn isOpen(self: *@This()) !bool {
            _ = self;
            return true;
        }
        pub fn reader(self: *@This()) !*std.Io.Reader {
            return &self.reader_state;
        }
        pub fn writer(self: *@This()) !*std.Io.Writer {
            return &self.writer_state;
        }
        pub fn flush(self: *@This()) !void {
            _ = self;
        }
        pub fn wasCanceled(_: *@This()) bool {
            return false;
        }
        pub fn remainingReadBytes(self: *@This()) !?u64 {
            _ = self;
            return null;
        }
    };

    var config = TConfiguration.default;
    const inner = try t.allocator.create(Inner);
    inner.* = .{
        .destroyed_flag = &inner_destroyed,
        .reader_state = .fixed(&.{}),
        .writer_state = undefined,
        .write_buf = undefined,
    };
    inner.writer_state = .fixed(&inner.write_buf);
    const inner_itf = TTransport.init(inner);

    const framed = try t.allocator.create(TFramedTransport);
    framed.* = try TFramedTransport.init(t.allocator, inner_itf, &config);
    var framed_itf = framed.interface();
    framed_itf.deinit();
    framed_itf.destroy(t.allocator);

    try t.expect(inner_destroyed);
}

test "flush and close send no frame when nothing is buffered" {
    var config = TConfiguration.default;

    const memory = try t.allocator.create(TTestingMemoryTransport);
    memory.* = try TTestingMemoryTransport.init(t.allocator, t.io);

    var framed = try TFramedTransport.init(t.allocator, memory.interface(), &config);
    defer {
        framed.deinit();
        memory.destroy(t.allocator);
    }

    try (try framed.writer()).writeAll("a");
    try framed.flush();
    try framed.flush();
    try framed.close();
    try t.expectEqualStrings("\x00\x00\x00\x01a", memory.buffer.written());
}

test "close drops unflushed data and closes the underlying transport" {
    var config = TConfiguration.default;

    var memory = try TTestingMemoryTransport.init(t.allocator, t.io);
    var underlying = memory.interface();
    const Closing = struct {
        var closed = false;
        fn close(_: *anyopaque) anyerror!void {
            closed = true;
        }
    };
    underlying.closeFn = Closing.close;

    var framed = try TFramedTransport.init(t.allocator, underlying, &config);
    defer framed.deinit();
    try (try framed.writer()).writeAll("unfinished");
    try framed.close();
    try t.expect(Closing.closed);
    try framed.flush();
    try t.expectEqualStrings("", memory.buffer.written());
}

fn createChainedTransport(allocator: Allocator) !void {
    const config = TConfiguration.default;
    const memory = try allocator.create(TTestingMemoryTransport);
    memory.* = TTestingMemoryTransport.init(allocator, t.io) catch unreachable;
    var handle = memory.interface();
    // Like a server, free the base transport when wrapping it fails, and the wrapper otherwise.
    defer {
        handle.deinit();
        handle.destroy(allocator);
    }

    var inner = TFramedTransportFactory.init(&config);
    var inner_itf = inner.interface();
    var outer = TFramedTransportFactory.initChained(&inner_itf, &config);
    handle = try outer.getTransport(allocator, &handle);
}

test "a chained factory frees everything when it runs out of memory" {
    try t.checkAllAllocationFailures(t.allocator, createChainedTransport, .{});
}
