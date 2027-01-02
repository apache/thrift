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

fn addGeneratedThriftModule(
    b: *std.Build,
    comptime name: []const u8,
    root: []const u8,
    thrift: *std.Build.Module,
) *std.Build.Module {
    const mod = b.addModule(name, .{
        .root_source_file = b.path(root),
    });
    mod.addImport("thrift", thrift);
    return mod;
}

pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{});

    const thrift = b.addModule("thrift", .{
        .root_source_file = b.path("../src/root.zig"),
        .target = target,
    });

    const gen_thrift = addGeneratedThriftModule(b, "thrift_test", "gen-zig/ThriftTest.zig", thrift);
    const gen_optional_required = addGeneratedThriftModule(b, "optional_required_test", "gen-zig/OptionalRequiredTest.zig", thrift);
    const gen_fuzz = addGeneratedThriftModule(b, "fuzz_test", "gen-zig/FuzzTestNoUuid.zig", thrift);
    const gen_constants_demo = addGeneratedThriftModule(b, "constants_demo", "gen-zig/ConstantsDemo.zig", thrift);
    const gen_service_inheritance = addGeneratedThriftModule(b, "service_inheritance", "gen-zig/service_inheritance.zig", thrift);
    const gen_allocatorless_union = addGeneratedThriftModule(b, "allocatorless_union", "gen-zig/allocatorless_union.zig", thrift);
    const gen_empty_union = addGeneratedThriftModule(b, "empty_union", "gen-zig/empty_union.zig", thrift);
    const gen_oneway = addGeneratedThriftModule(b, "oneway_test", "gen-zig/oneway.zig", thrift);
    const gen_default_values = addGeneratedThriftModule(b, "default_values", "gen-zig/default_values.zig", thrift);
    const gen_optional_fields = addGeneratedThriftModule(b, "optional_fields", "gen-zig/optional_fields.zig", thrift);
    const gen_union_values = addGeneratedThriftModule(b, "union_values", "gen-zig/union_values.zig", thrift);
    const gen_container_defaults = addGeneratedThriftModule(b, "container_defaults", "gen-zig/container_defaults.zig", thrift);
    const gen_name_clashes = addGeneratedThriftModule(b, "name_clashes", "gen-zig/name_clashes.zig", thrift);
    const gen_enum_aliases = addGeneratedThriftModule(b, "enum_aliases", "gen-zig/enum_aliases.zig", thrift);
    const gen_printing = addGeneratedThriftModule(b, "printing", "gen-zig/printing.zig", thrift);
    const gen_container_keys = addGeneratedThriftModule(b, "container_keys", "gen-zig/container_keys.zig", thrift);
    const gen_args_evolution = addGeneratedThriftModule(b, "args_evolution", "gen-zig/args_evolution.zig", thrift);
    const gen_string_escapes = addGeneratedThriftModule(b, "string_escapes", "gen-zig/string_escapes.zig", thrift);
    const gen_recursive_types = addGeneratedThriftModule(b, "recursive_types", "gen-zig/recursive_types.zig", thrift);
    const gen_recursive = addGeneratedThriftModule(b, "recursive", "gen-zig/Recursive.zig", thrift);
    const gen_references = addGeneratedThriftModule(b, "references", "gen-zig/references.zig", thrift);
    const gen_same_name = addGeneratedThriftModule(b, "same_name", "gen-zig/common.zig", thrift);
    const gen_upper_case_includes = addGeneratedThriftModule(b, "upper_case_includes", "gen-zig/UpperCaseIncludes.zig", thrift);

    const tests = b.addTest(.{
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/integration_tests.zig"),
            .target = target,
            .imports = &.{
                .{ .name = "thrift", .module = thrift },
                .{ .name = "thrift_test", .module = gen_thrift },
                .{ .name = "optional_required_test", .module = gen_optional_required },
                .{ .name = "fuzz_test", .module = gen_fuzz },
                .{ .name = "constants_demo", .module = gen_constants_demo },
                .{ .name = "service_inheritance", .module = gen_service_inheritance },
                .{ .name = "allocatorless_union", .module = gen_allocatorless_union },
                .{ .name = "empty_union", .module = gen_empty_union },
                .{ .name = "oneway_test", .module = gen_oneway },
                .{ .name = "default_values", .module = gen_default_values },
                .{ .name = "optional_fields", .module = gen_optional_fields },
                .{ .name = "union_values", .module = gen_union_values },
                .{ .name = "container_defaults", .module = gen_container_defaults },
                .{ .name = "name_clashes", .module = gen_name_clashes },
                .{ .name = "enum_aliases", .module = gen_enum_aliases },
                .{ .name = "printing", .module = gen_printing },
                .{ .name = "container_keys", .module = gen_container_keys },
                .{ .name = "args_evolution", .module = gen_args_evolution },
                .{ .name = "string_escapes", .module = gen_string_escapes },
                .{ .name = "recursive_types", .module = gen_recursive_types },
                .{ .name = "recursive", .module = gen_recursive },
                .{ .name = "references", .module = gen_references },
                .{ .name = "same_name", .module = gen_same_name },
                .{ .name = "upper_case_includes", .module = gen_upper_case_includes },
            },
        }),
    });

    const run_tests = b.addRunArtifact(tests);

    const test_step = b.step("test", "Run generated-code integration tests");
    test_step.dependOn(&run_tests.step);
}
