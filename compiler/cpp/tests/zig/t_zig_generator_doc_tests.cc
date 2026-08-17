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

#include "../cpp/t_cpp_generator_test_utils.h"

#include <algorithm>
#include <memory>
#include <string>
#include <utility>

using std::map;
using std::string;
using cpp_generator_test_utils::join_path;
using cpp_generator_test_utils::parse_thrift_for_test;
using cpp_generator_test_utils::read_file;

namespace {

string zig_test_source_dir() {
    string file = __FILE__;
    std::replace(file.begin(), file.end(), '\\', '/');
    const size_t slash = file.rfind('/');
    return (slash == string::npos) ? string(".") : file.substr(0, slash);
}

} // namespace

TEST_CASE("t_zig_generator keeps the doc comments of all definitions", "[functional]")
{
    const string thrift_path = join_path(zig_test_source_dir(), "test_zig_docs.thrift");
    const string program_name = "test_zig_docs";

    map<string, string> parsed_options;
    std::unique_ptr<t_program> program(new t_program(thrift_path, program_name));
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "zig", parsed_options, ""));
    REQUIRE(gen != nullptr);
    REQUIRE_NOTHROW(gen->generate_program());

    const string generated = read_file("gen-zig/test_zig_docs.zig");
    REQUIRE(!generated.empty());

    // Each comment has to be on the line right before its definition.
    const std::pair<string, string> documented[] = {
        {"typedef", "pub const Id = i32;"},
        {"enum", "pub const Color = enum(i32) {"},
        {"enum value", "RED = 1,"},
        {"enum alias", "pub const CRIMSON: @This() = .RED;"},
        {"constant", "pub const LIMIT: i32 = 1;"},
        {"container constant", "pub const LIMITS = struct {"},
        {"struct", "pub const Item = struct {"},
        {"field", "id: i32,"},
        {"union", "pub const Choice = union(enum) {"},
        {"union member", "number: i32,"},
        {"exception", "pub const Failure = struct {"},
        {"exception field", "code: i32,"},
        {"service", "pub const PingerHandler = struct {"},
        {"function", "fn ping("},
    };
    for (const auto& entry : documented) {
        const string comment = "// The " + entry.first + ".\n";
        INFO(comment << entry.second);
        const size_t start = generated.find(comment);
        CHECK(start != string::npos);
        if (start != string::npos) {
            const size_t next = generated.find_first_not_of(' ', start + comment.size());
            CHECK(generated.compare(next, entry.second.size(), entry.second) == 0);
        }
    }
}
