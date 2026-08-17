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
const service_inheritance = @import("service_inheritance");

const t = std.testing;

test "grandchild service includes full inheritance chain RPCs" {
    comptime {
        if (!@hasDecl(service_inheritance.TGrandchildClient, "base_ping")) {
            @compileError("TGrandchildClient missing base_ping from grandparent Base service");
        }
        if (!@hasDecl(service_inheritance.TGrandchildClient, "child_ping")) {
            @compileError("TGrandchildClient missing child_ping from parent Child service");
        }
        if (!@hasField(service_inheritance.GrandchildHandler, "__base_pingFn")) {
            @compileError("GrandchildHandler missing __base_pingFn from grandparent Base service");
        }
        if (!@hasField(service_inheritance.GrandchildHandler, "__child_pingFn")) {
            @compileError("GrandchildHandler missing __child_pingFn from parent Child service");
        }
        if (!@hasDecl(service_inheritance.GrandchildProcessor, "process_base_ping")) {
            @compileError("GrandchildProcessor missing process_base_ping from grandparent Base service");
        }
        if (!@hasDecl(service_inheritance.GrandchildProcessor, "process_child_ping")) {
            @compileError("GrandchildProcessor missing process_child_ping from parent Child service");
        }
    }
}

/// Calls `ping(value)` on a processor and returns the type of the reply.
fn ping(processor: anytype, value: i32) !thrift.TMessageType {
    const config = thrift.TConfiguration.default;
    var requests: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer requests.deinit();
    var requests_itf = requests.interface();
    var request_inst: thrift.TBinaryProtocol = try .init(t.allocator, &requests_itf, &config);
    defer request_inst.deinit();
    var request = request_inst.interface();
    var args: service_inheritance.ChildOfEmptyPingArgs = .{ .value = value };
    try request.writeMessageBegin(.{ .allocator = undefined, .name = "ping", .msgType = .Call, .sequenceNumber = 1 });
    try args.writeToProtocol(&request);
    try request.writeMessageEnd();
    try request.flush();

    var replies: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer replies.deinit();
    var replies_itf = replies.interface();
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &requests_itf, &config);
    defer in_inst.deinit();
    var in = in_inst.interface();
    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &replies_itf, &config);
    defer out_inst.deinit();
    var out = out_inst.interface();
    try processor.process(&in, &out);

    var reply_inst: thrift.TBinaryProtocol = try .init(t.allocator, &replies_itf, &config);
    defer reply_inst.deinit();
    var reply = reply_inst.interface();
    var ident = try reply.readMessageBegin(t.allocator);
    defer ident.deinit();
    return ident.msgType;
}

test "service without methods replies that the method is unknown" {
    const Handler = struct {};
    var handler: Handler = .{};
    var handler_itf = service_inheritance.EmptyHandler.init(&handler);
    var processor: service_inheritance.EmptyProcessor = .{ .allocator = t.allocator, .handler = &handler_itf };
    _ = processor.interface();
    try t.expectEqual(.Exception, try ping(&processor, 1));
    _ = &service_inheritance.TEmptyClient.init;
}

test "service without own methods has the methods of its parent" {
    const Handler = struct {
        pinged: i32 = 0,

        pub fn ping(self: *@This(), value: i32) !service_inheritance.ChildOfEmptyPingResult {
            self.pinged = value;
            return .success(value);
        }
    };
    var handler: Handler = .{};
    var handler_itf = service_inheritance.EmptyChildHandler.init(&handler);
    var processor: service_inheritance.EmptyChildProcessor = .{ .allocator = t.allocator, .handler = &handler_itf };
    try t.expectEqual(.Reply, try ping(&processor, 5));
    try t.expectEqual(5, handler.pinged);
}
