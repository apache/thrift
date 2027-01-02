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
const thrift_test = @import("thrift_test");

const t = std.testing;

// testMultiException declares exceptions with field ids 1 and 2.
const multi = "testMultiException";

fn beginReply(prot: *thrift.TBinaryProtocol, method: []const u8, sequenceNumber: i32) !void {
    try prot.writeMessageBegin(.{
        .allocator = undefined,
        .name = method,
        .msgType = .Reply,
        .sequenceNumber = sequenceNumber,
    });
    try prot.writeStructBegin(.{ .allocator = undefined, .name = "" });
}

fn endReply(prot: *thrift.TBinaryProtocol) !void {
    try prot.writeFieldStop();
    try prot.writeStructEnd();
    try prot.writeMessageEnd();
    try prot.flush();
}

fn writeText(prot: *thrift.TBinaryProtocol, text: []const u8) !void {
    var value: thrift.String = try .initFromSlice(t.allocator, text);
    defer value.deinit();
    try prot.writeString(value);
}

/// Writes a struct field that holds an Xception.
fn writeXceptionField(prot: *thrift.TBinaryProtocol, id: i16) !void {
    try prot.writeFieldBegin(.{ .allocator = undefined, .name = "", .fieldType = .Struct, .id = id });
    try prot.writeStructBegin(.{ .allocator = undefined, .name = "" });
    try prot.writeFieldBegin(.{ .allocator = undefined, .name = "", .fieldType = .I32, .id = 1 });
    try prot.writeI32(1001);
    try prot.writeFieldEnd();
    try prot.writeFieldBegin(.{ .allocator = undefined, .name = "", .fieldType = .String, .id = 2 });
    try writeText(prot, "boom");
    try prot.writeFieldEnd();
    try prot.writeFieldStop();
    try prot.writeStructEnd();
    try prot.writeFieldEnd();
}

/// Connects a client to replies that were written in advance.
const Fixture = struct {
    replies: thrift.transport.TTestingMemoryTransport,
    replies_itf: thrift.TTransport = undefined,
    requests: thrift.transport.TTestingMemoryTransport,
    requests_itf: thrift.TTransport = undefined,
    config: thrift.TConfiguration = .default,
    server: thrift.TBinaryProtocol = undefined,
    in: thrift.TBinaryProtocol = undefined,
    in_itf: thrift.TProtocol = undefined,
    out: thrift.TBinaryProtocol = undefined,
    out_itf: thrift.TProtocol = undefined,
    client: thrift_test.TThriftTestClient = undefined,
    arg: thrift.String,

    fn create() !*Fixture {
        const self = try t.allocator.create(Fixture);
        self.* = .{
            .replies = try .init(t.allocator, t.io),
            .requests = try .init(t.allocator, t.io),
            .arg = try .initFromSlice(t.allocator, "arg"),
        };
        self.replies_itf = self.replies.interface();
        self.requests_itf = self.requests.interface();
        self.server = try .init(t.allocator, &self.replies_itf, &self.config);
        return self;
    }

    /// Call once all replies are written: the memory transport's reader sees only those.
    fn connect(self: *Fixture) !void {
        self.in = try .init(t.allocator, &self.replies_itf, &self.config);
        self.in_itf = self.in.interface();
        self.out = try .init(t.allocator, &self.requests_itf, &self.config);
        self.out_itf = self.out.interface();
        self.client = .init(t.allocator, &self.in_itf, &self.out_itf);
    }

    fn call(self: *Fixture) !thrift_test.ThriftTestTestMultiExceptionClientResult {
        return self.client.testMultiException(self.arg, self.arg);
    }

    /// The next reply is a declared exception, which is only readable if the stream is in sync.
    fn expectNextReplyIsReadable(self: *Fixture) !void {
        var result = try self.call();
        defer result.deinit();
        try t.expectEqual(@as(i32, 1001), result.err.err1.errorCode);
        try t.expectEqualStrings("boom", result.err.err1.message.contents);
        try self.replies.expectFullyConsumed();
    }

    fn destroy(self: *Fixture) void {
        self.arg.deinit();
        self.replies.deinit();
        self.requests.deinit();
        t.allocator.destroy(self);
    }
};

test "an exception unknown to the client leaves the connection usable" {
    const fixture = try Fixture.create();
    defer fixture.destroy();

    try beginReply(&fixture.server, multi, 1);
    try writeXceptionField(&fixture.server, 3);
    try endReply(&fixture.server);
    try beginReply(&fixture.server, multi, 2);
    try writeXceptionField(&fixture.server, 1);
    try endReply(&fixture.server);
    try fixture.connect();

    var result = try fixture.call();
    defer result.deinit();
    try t.expect(result.err == ._unknown);
    try t.expectError(error.ErrorResult, result.get());
    try fixture.expectNextReplyIsReadable();
}

test "a declared exception with another wire type is skipped" {
    const fixture = try Fixture.create();
    defer fixture.destroy();

    try beginReply(&fixture.server, multi, 1);
    try fixture.server.writeFieldBegin(.{ .allocator = undefined, .name = "", .fieldType = .String, .id = 1 });
    try writeText(&fixture.server, "not a struct");
    try fixture.server.writeFieldEnd();
    try endReply(&fixture.server);
    try beginReply(&fixture.server, multi, 2);
    try writeXceptionField(&fixture.server, 1);
    try endReply(&fixture.server);
    try fixture.connect();

    var result = try fixture.call();
    defer result.deinit();
    try t.expect(result.err == ._unknown);
    try t.expectError(error.ErrorResult, result.get());
    try fixture.expectNextReplyIsReadable();
}

test "unknown fields around a declared exception are skipped" {
    const fixture = try Fixture.create();
    defer fixture.destroy();

    try beginReply(&fixture.server, multi, 1);
    try writeXceptionField(&fixture.server, 3);
    try writeXceptionField(&fixture.server, 1);
    try writeXceptionField(&fixture.server, 4);
    try endReply(&fixture.server);
    try fixture.connect();

    try fixture.expectNextReplyIsReadable();
}

test "void methods report an unknown exception as an error result" {
    const fixture = try Fixture.create();
    defer fixture.destroy();

    // testException declares field id 1, testVoid declares no exceptions.
    try beginReply(&fixture.server, "testException", 1);
    try writeXceptionField(&fixture.server, 2);
    try endReply(&fixture.server);
    try beginReply(&fixture.server, "testVoid", 2);
    try writeXceptionField(&fixture.server, 1);
    try endReply(&fixture.server);
    try beginReply(&fixture.server, "testVoid", 3);
    try endReply(&fixture.server);
    try fixture.connect();

    var declared = try fixture.client.testException(fixture.arg);
    defer declared.deinit();
    try t.expect(declared.err == ._unknown);

    var undeclared = try fixture.client.testVoid();
    defer undeclared.deinit();
    try t.expect(undeclared.err == ._unknown);

    var success = try fixture.client.testVoid();
    defer success.deinit();
    try t.expect(success == .result);
    try fixture.replies.expectFullyConsumed();
}

test "an unknown exception cannot be written as a reply" {
    const fixture = try Fixture.create();
    defer fixture.destroy();

    var out = fixture.server.interface();
    var result = thrift_test.ThriftTestTestExceptionResult.fail(._unknown);
    defer result.deinit();
    const ident: thrift.protocol.TMessageIdentifier = .{
        .allocator = undefined,
        .name = "testException",
        .msgType = .Reply,
        .sequenceNumber = 1,
    };
    // Reported before anything is written, so the server can still send an exception message.
    try t.expectError(error.UnexpectedErrorResult, thrift.server.writeReply(ident, &result, &out));
    try t.expectEqual(@as(usize, 0), fixture.replies.buffer.written().len);
}
