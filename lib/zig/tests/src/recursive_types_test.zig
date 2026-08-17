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
const recursive = @import("recursive_types");
const shared = @import("recursive"); // test/Recursive.thrift
const references = @import("references");

const t = std.testing;

fn roundTrip(comptime Protocol: type, value: anytype) !void {
    const T = @TypeOf(value.*);
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    var config = thrift.TConfiguration.default;

    var out_inst: Protocol = try .init(t.allocator, &transport_itf, &config);
    defer out_inst.deinit();
    var out_prot = out_inst.interface();
    try value.writeToProtocol(&out_prot);
    try out_prot.flush();

    var in_inst: Protocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in_prot = in_inst.interface();
    var read = try T.readFromProtocol(t.allocator, &in_prot);
    defer read.deinit();
    try t.expect(value.eql(read));
}

fn hashOf(value: anytype) u64 {
    var hasher = std.hash.Wyhash.init(0);
    value.hash(&hasher);
    return hasher.final();
}

fn check(value: anytype) !void {
    try roundTrip(thrift.TBinaryProtocol, value);
    try roundTrip(thrift.TCompactProtocol, value);

    var copy = try value.clone(t.allocator);
    defer copy.deinit();
    try t.expect(value.eql(copy));
    try t.expectEqual(hashOf(value), hashOf(&copy));

    var printed: std.Io.Writer.Allocating = .init(t.allocator);
    defer printed.deinit();
    try value.format(&printed.writer);
    try t.expect(printed.written().len > 0);
}

fn tree(item: i32) !recursive.Tree {
    var value = try recursive.Tree.initDefault(t.allocator);
    value.item = item;
    return value;
}

test "struct recursion through a list and a map value" {
    var root = try tree(1);
    defer root.deinit();
    var child = try tree(2);
    try child.children.append(try tree(3));
    try root.children.append(child);
    try root.named.put(try .initFromSlice(t.allocator, "four"), try tree(4));

    try check(&root);
    try t.expectEqual(@as(i32, 3), root.children.items()[0].children.items()[0].item);
}

fn nested(item: i32) !recursive.Nested {
    var value = try recursive.Nested.initDefault(t.allocator);
    value.item = item;
    return value;
}

test "struct recursion through a set and a map key" {
    var root = try nested(1);
    defer root.deinit();
    try root.members.put(try nested(2));
    try root.members.put(try nested(3));
    try root.members.put(try nested(3));
    try root.weights.put(try nested(4), 40);

    try check(&root);
    try t.expectEqual(@as(usize, 2), root.members.count());
}

test "union recursion" {
    var inner: thrift.List(recursive.Expression) = .init(t.allocator);
    try inner.append(.{ .number = 1 });
    try inner.append(.{ .number = 2 });
    var outer: thrift.List(recursive.Expression) = .init(t.allocator);
    try outer.append(.{ .sum = inner });
    var root: recursive.Expression = .{ .sum = outer };
    defer root.deinit();

    try check(&root);
}

test "exception recursion" {
    var root = try recursive.Failure.init(t.allocator, .{
        .message = try .initFromSlice(t.allocator, "outer"),
        .causes = .init(t.allocator),
    });
    defer root.deinit();
    try root.causes.append(try recursive.Failure.initDefault(t.allocator));

    try check(&root);
}

test "mutual recursion" {
    var root = try recursive.Folder.initDefault(t.allocator);
    defer root.deinit();
    var entry = try recursive.Entry.initDefault(t.allocator);
    entry.folder = try recursive.Folder.initDefault(t.allocator);
    entry.__isset.folder = true;
    try root.entries.append(entry);

    try check(&root);
}

test "a struct that is used more than once is not recursive" {
    var root = try recursive.Shared.initDefault(t.allocator);
    defer root.deinit();

    try check(&root);
}

fn list(length: i16) !shared.RecList {
    var value = try shared.RecList.initDefault(t.allocator);
    errdefer value.deinit();
    value.item = length;
    if (length > 1) value.nextitem = try .init(t.allocator, try list(length - 1));
    return value;
}

test "struct recursion through a reference" {
    var root = try list(4);
    defer root.deinit();

    try check(&root);
    try t.expectEqual(@as(i16, 2), root.nextitem.?.value.nextitem.?.value.item);
    try t.expect(root.nextitem.?.value.nextitem.?.value.nextitem.?.value.nextitem == null);

    var other = try root.clone(t.allocator);
    defer other.deinit();
    other.nextitem.?.value.item = 9;
    try t.expect(!root.eql(other));
}

test "mutual recursion through a reference" {
    var co = try shared.CoRec.initDefault(t.allocator);
    defer co.deinit();
    try t.expect(co.other == null);
    co.other = try .initDefault(t.allocator);
    co.other.?.value.other.other = try .initDefault(t.allocator);
    try check(&co);

    var co_union: shared.CoUnion = .{ .other = try .init(t.allocator, .{
        .other = .{ .other = try .init(t.allocator, .{ ._unknown = {} }) },
    }) };
    defer co_union.deinit();
    try check(&co_union);

    var co_error = try shared.CoError.init(t.allocator, .{ .other = try .initDefault(t.allocator) });
    defer co_error.deinit();
    try check(&co_error);
}

test "a list of recursive structs" {
    var vector = try shared.VectorTest.initDefault(t.allocator);
    defer vector.deinit();
    try vector.lister.append(try list(2));
    try vector.lister.append(try list(3));
    try check(&vector);
}

test "references follow the requiredness of their field" {
    var value = try references.Requiredness.init(t.allocator, .{ .required_point = try .initDefault(t.allocator) });
    defer value.deinit();
    try t.expectEqual(@as(i32, 1), value.required_point.value.x);
    try t.expect(value.plain_point == null);
    try t.expect(value.optional_point == null);
    try t.expectEqual(@as(i32, 5), value.defaulted_point.?.value.y);
    try t.expectEqual(@as(i32, 6), value.required_defaulted_point.value.x);
    try check(&value);

    var constant = try references.CONSTANT.const_value(t.allocator);
    defer constant.deinit();
    try t.expectEqual(@as(i32, 7), constant.required_point.value.x);
    try t.expectEqual(@as(i32, 8), constant.optional_point.?.value.y);
    try check(&constant);

    var negated = try references.NEGATED.const_value(t.allocator);
    defer negated.deinit();
    try t.expectEqual(@as(i32, 3), negated.negated.value.number);
    try check(&negated);
}

test "a required reference can be part of a cycle that another field ends" {
    var outer = try references.Outer.initDefault(t.allocator);
    defer outer.deinit();
    outer.inner.value.again = try .initDefault(t.allocator);
    try check(&outer);

    var owner = try references.Owner.initDefault(t.allocator);
    defer owner.deinit();
    owner.owned.value.owner = try .initDefault(t.allocator);
    try check(&owner);
}

test "a union ends a cycle even if its member has a default value" {
    var holder = try references.Holder.initDefault(t.allocator);
    defer holder.deinit();
    try t.expect(holder.defaulted.value.* == ._unknown);
    holder.defaulted.value.* = .{ .holder = try .initDefault(t.allocator) };
    try check(&holder);
}

test "references to all types" {
    var empty = try references.AnyType.initDefault(t.allocator);
    defer empty.deinit();
    try t.expect(empty.number == null and empty.items == null);
    try check(&empty);

    var value = try references.AnyType.init(t.allocator, .{
        .flag = try .init(t.allocator, true),
        .number = try .init(t.allocator, 1),
        .ratio = try .init(t.allocator, 0.5),
        .text = try .init(t.allocator, try .initFromSlice(t.allocator, "text")),
        .data = try .init(t.allocator, try .initFromSlice(t.allocator, "data")),
        .id = try .init(t.allocator, try .parse("12345678-1234-1234-1234-123456789abc")),
        .color = try .init(t.allocator, .BLUE),
        .items = try .init(t.allocator, .init(t.allocator)),
        .tags = try .init(t.allocator, .init(t.allocator)),
        .named = try .init(t.allocator, .init(t.allocator)),
    });
    defer value.deinit();
    try value.items.?.value.append(try references.AnyType.initDefault(t.allocator));
    try value.tags.?.value.put(try .initFromSlice(t.allocator, "tag"));
    try value.named.?.value.put(
        try .initFromSlice(t.allocator, "name"),
        try references.AnyType.initDefault(t.allocator),
    );
    try check(&value);

    var other = try value.clone(t.allocator);
    defer other.deinit();
    other.number.?.value.* = 2;
    try t.expectEqual(@as(i32, 1), value.number.?.value.*);
    try t.expect(!value.eql(other));
}

test "default values and constants of references to all types" {
    var required = try references.AnyRequired.initDefault(t.allocator);
    defer required.deinit();
    try t.expectEqual(@as(i32, 0), required.number.value.*);
    try t.expectEqualStrings("", required.text.value.contents);
    try t.expectEqual(references.Color.RED, required.color.value.*);
    try check(&required);

    var defaulted = try references.AnyDefaulted.initDefault(t.allocator);
    defer defaulted.deinit();
    try t.expectEqual(@as(i32, 3), defaulted.number.?.value.*);
    try t.expectEqualStrings("text", defaulted.text.?.value.contents);
    try t.expectEqual(references.Color.BLUE, defaulted.color.?.value.*);
    try t.expectEqual(@as(usize, 2), defaulted.numbers.?.value.count());
    try t.expectEqual(@as(f64, 1.5), defaulted.ratio.value.*);
    try check(&defaulted);

    var constant = try references.ANY.const_value(t.allocator);
    defer constant.deinit();
    try t.expectEqual(@as(i32, 4), constant.number.?.value.*);
    try check(&constant);

    var number = try references.NUMBER.const_value(t.allocator);
    defer number.deinit();
    try t.expectEqual(@as(i32, 5), number.number.value.*);
    try check(&number);

    var items: references.AnyUnion = .{ .items = try .init(t.allocator, .init(t.allocator)) };
    defer items.deinit();
    try items.items.value.append(try number.clone(t.allocator));
    try check(&items);
}

test "references have no effect on parameters" {
    const Handler = struct {
        pub fn swap(_: *@This(), pair: references.Pair, _: i32) !references.ReferencesSwapResult {
            return .success(pair);
        }
    };
    var handler: Handler = .{};
    _ = references.ReferencesHandler.init(&handler);
}

fn buildAndCopy(allocator: std.mem.Allocator) !void {
    var constant = try references.CONSTANT.const_value(allocator);
    defer constant.deinit();
    var copy = try constant.clone(allocator);
    defer copy.deinit();
    var negated = try references.NEGATED.const_value(allocator);
    defer negated.deinit();
    var outer = try references.Outer.initDefault(allocator);
    defer outer.deinit();
    var any = try references.ANY.const_value(allocator);
    defer any.deinit();
    var any_copy = try any.clone(allocator);
    defer any_copy.deinit();
    var required = try references.AnyRequired.initDefault(allocator);
    defer required.deinit();
    var defaulted = try references.AnyDefaulted.initDefault(allocator);
    defer defaulted.deinit();
}

fn readList(allocator: std.mem.Allocator, bytes: []const u8) !void {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    try (try transport.writer()).writeAll(bytes);
    var transport_itf = transport.interface();
    var config = thrift.TConfiguration.default;
    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in_prot = in_inst.interface();
    var read = try shared.RecList.readFromProtocol(allocator, &in_prot);
    defer read.deinit();
}

test "references free everything when an allocation fails" {
    try t.checkAllAllocationFailures(t.allocator, buildAndCopy, .{});
    // three nodes; the field for the next one is sent twice in the first
    const leaf = "\x06\x00\x03\x00\x01\x00";
    const middle = "\x0c\x00\x01" ++ leaf ++ leaf;
    const bytes = "\x0c\x00\x01" ++ middle ++ "\x0c\x00\x01" ++ middle ++ leaf;
    try t.checkAllAllocationFailures(t.allocator, readList, .{bytes});
}

test "reading nested references stops at the recursion limit" {
    const nested_fields: [1000][3]u8 = @splat("\x0c\x00\x01".*);
    try t.expectError(error.RecursionLimitExceeded, readList(t.allocator, std.mem.asBytes(&nested_fields)));
}

test "reading stops at the recursion limit" {
    var transport: thrift.transport.TTestingMemoryTransport = try .init(t.allocator, t.io);
    defer transport.deinit();
    var transport_itf = transport.interface();
    var config = thrift.TConfiguration.default;
    config.recursionLimit = 4;

    // A chain of trees that never ends as far as the reader is concerned.
    const writer = try transport.writer();
    for (0..10) |_| try writer.writeAll("\x0f\x00\x02\x0c\x00\x00\x00\x01");

    var in_inst: thrift.TBinaryProtocol = try .init(t.allocator, &transport_itf, &config);
    defer in_inst.deinit();
    var in_prot = in_inst.interface();
    try t.expectError(
        error.RecursionLimitExceeded,
        recursive.Tree.readFromProtocol(t.allocator, &in_prot),
    );
}
