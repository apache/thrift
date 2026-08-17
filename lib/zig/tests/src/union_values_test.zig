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
const uv = @import("union_values");

const t = std.testing;

fn text(contents: []const u8) !uv.Value {
    return .{ .text = try .initFromSlice(t.allocator, contents) };
}

fn inner(contents: []const u8) !uv.Value {
    return .{ .inner = try .init(t.allocator, .{ .text = try .initFromSlice(t.allocator, contents) }) };
}

fn valueList() !thrift.List(uv.Value) {
    var list: thrift.List(uv.Value) = .init(t.allocator);
    try list.append(try text("a"));
    try list.append(.{ .number = 1 });
    try list.append(try inner("b"));
    try list.append(._unknown);
    return list;
}

fn filled() !uv.Containers {
    var value_set: thrift.Set(uv.Value) = .init(t.allocator);
    try value_set.put(try text("a"));
    try value_set.put(try text("a")); // a duplicate
    try value_set.put(try inner("a"));
    try value_set.put(.{ .number = 1 });
    var by_name: thrift.Map(thrift.String, uv.Value) = .init(t.allocator);
    try by_name.put(try .initFromSlice(t.allocator, "key"), try text("old"));
    try by_name.put(try .initFromSlice(t.allocator, "key"), try text("new"));
    var by_value: thrift.Map(uv.Value, uv.Value) = .init(t.allocator);
    try by_value.put(try text("key"), try inner("value"));
    try by_value.put(.{ .number = 2 }, .{ .number = 3 });
    var nested: thrift.List(thrift.List(uv.Value)) = .init(t.allocator);
    try nested.append(try valueList());
    try nested.append(.init(t.allocator));
    var scalars: thrift.List(uv.Scalar) = .init(t.allocator);
    try scalars.append(.{ .number = 4 });
    try scalars.append(.{ .flag = true });
    var by_scalar: thrift.Map(uv.Scalar, uv.Scalar) = .init(t.allocator);
    try by_scalar.put(.{ .flag = false }, .{ .number = 5 });

    return .init(t.allocator, .{
        .value_list = try valueList(),
        .value_set = value_set,
        .by_name = by_name,
        .by_value = by_value,
        .nested = nested,
        .scalars = scalars,
        .by_scalar = by_scalar,
        .maybe = try valueList(),
    });
}

fn expectRoundTrip(factory: *thrift.TProtocolFactory) !void {
    var value = try filled();
    defer value.deinit();

    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    var out = try factory.getProtocol(t.allocator, &transport_itf);
    defer {
        out.deinit();
        out.destroy(t.allocator);
    }
    try value.writeToProtocol(&out);
    try out.flush();

    var in = try factory.getProtocol(t.allocator, &transport_itf);
    defer {
        in.deinit();
        in.destroy(t.allocator);
    }
    var decoded = try uv.Containers.readFromProtocol(t.allocator, &in);
    defer decoded.deinit();
    try t.expect(value.eql(decoded));
    try t.expectEqualStrings("b", decoded.nested.items()[0].items()[2].inner.text.contents);
    try transport.expectFullyConsumed();
}

test "unions in containers round trip" {
    const config = thrift.TConfiguration.default;
    var binary = thrift.TBinaryProtocolFactory.init(&config);
    var binary_itf = binary.interface();
    try expectRoundTrip(&binary_itf);
    var compact = thrift.TCompactProtocolFactory.init(&config);
    var compact_itf = compact.interface();
    try expectRoundTrip(&compact_itf);
}

test "unions in containers are cloned, compared and looked up by value" {
    var value = try filled();
    defer value.deinit();
    try t.expectEqual(3, value.value_set.count());
    try t.expectEqual(1, value.by_name.count());
    try t.expectEqual(3, value.by_value.get(.{ .number = 2 }).?.number);
    try t.expectEqual(5, value.by_scalar.get(.{ .flag = false }).?.number);

    var copy = try value.clone(t.allocator);
    defer copy.deinit();
    try t.expect(value.eql(copy));
    copy.scalars.items()[0] = .{ .flag = true };
    try t.expect(!value.eql(copy));
}

const EchoHandler = struct {
    pub fn getValue(_: *EchoHandler, value: uv.Value) !uv.UnionServiceGetValueResult {
        return .success(try value.clone(t.allocator));
    }

    pub fn getScalar(_: *EchoHandler, value: uv.Scalar) !uv.UnionServiceGetScalarResult {
        return .success(value);
    }

    pub fn getValues(_: *EchoHandler, values: thrift.List(uv.Value)) !uv.UnionServiceGetValuesResult {
        return .success(try values.clone(t.allocator));
    }
};

/// Runs one call through the generated processor and reads the reply with the generated client.
fn call(comptime name: []const u8, args: anytype, argument: anytype) !@typeInfo(@typeInfo(@TypeOf(@field(uv.TUnionServiceClient, name))).@"fn".return_type.?).error_union.payload {
    const config = thrift.TConfiguration.default;
    var request: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer request.deinit();
    var request_itf = request.interface();
    var reply: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer reply.deinit();
    var reply_itf = reply.interface();

    var out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &request_itf, &config);
    var out = out_inst.interface();
    try out.writeMessageBegin(.{ .allocator = undefined, .name = name, .msgType = .Call, .sequenceNumber = 1 });
    try args.writeToProtocol(&out);
    try out.writeMessageEnd();
    try out.flush();

    var stub: EchoHandler = .{};
    var handler = uv.UnionServiceHandler.init(&stub);
    var processor = uv.UnionServiceProcessor{ .allocator = t.allocator, .handler = &handler };
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &request_itf, &config);
    var in = in_inst.interface();
    var reply_out_inst: thrift.TBinaryProtocol = try .init(t.allocator, &reply_itf, &config);
    var reply_out = reply_out_inst.interface();
    try processor.process(&in, &reply_out);

    var reply_in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &reply_itf, &config);
    var reply_in = reply_in_inst.interface();
    var client = uv.TUnionServiceClient.init(t.allocator, &reply_in, &out);
    return @field(uv.TUnionServiceClient, name)(&client, argument);
}

test "service methods return unions" {
    var value = try inner("returned");
    defer value.deinit();
    var value_args = uv.UnionServiceGetValueArgs{ .value = value };
    var value_result = try call("getValue", &value_args, value);
    defer value_result.deinit();
    try t.expect(value.eql(try value_result.get()));

    const scalar: uv.Scalar = .{ .number = 8 };
    var scalar_args = uv.UnionServiceGetScalarArgs{ .value = scalar };
    var scalar_result = try call("getScalar", &scalar_args, scalar);
    defer scalar_result.deinit();
    try t.expectEqual(8, (try scalar_result.get()).number);

    var values = try valueList();
    defer values.deinit();
    var values_args = uv.UnionServiceGetValuesArgs{ .values = values };
    var values_result = try call("getValues", &values_args, values);
    defer values_result.deinit();
    try t.expect(values.eql(try values_result.get()));
}
