// Licensed to the Apache Software Foundation(ASF) under one
// or more contributor license agreements.See the NOTICE file
// distributed with this work for additional information
// regarding copyright ownership.The ASF licenses this file
// to you under the Apache License, Version 2.0 (the
// "License"); you may not use this file except in compliance
// with the License. You may obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing,
// software distributed under the License is distributed on an
// "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
// KIND, either express or implied. See the License for the
// specific language governing permissions and limitations
// under the License.

#include "t_cpp_generator_test_utils.h"

using std::string;
using std::map;
using cpp_generator_test_utils::read_file;
using cpp_generator_test_utils::source_dir;
using cpp_generator_test_utils::join_path;
using cpp_generator_test_utils::parse_thrift_for_test;

// A handler exception the IDL does not declare must reach the client as INTERNAL_ERROR, the type
// the Java, Python and Go processors use, and not as the generic UNKNOWN.
TEST_CASE("t_cpp_generator reports an undeclared handler exception as INTERNAL_ERROR", "[functional]")
{
    string path = join_path(source_dir(), "test_undeclared_exception.thrift");
    string name = "test_undeclared_exception";
    map<string, string> parsed_options;
    string option_string = "";

    std::unique_ptr<t_program> program(new t_program(path, name));
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "cpp", parsed_options, option_string));
    REQUIRE(gen != nullptr);
    REQUIRE_NOTHROW(gen->generate_program());

    string generated = read_file("gen-cpp/Undeclared.cpp");
    REQUIRE(!generated.empty());

    const string internal_error =
        "::apache::thrift::TApplicationException x(::apache::thrift::TApplicationException::"
        "INTERNAL_ERROR, e.what());";
    REQUIRE(generated.find(internal_error) != string::npos);
    REQUIRE(generated.find("TApplicationException x(e.what());") == string::npos);
}

// The concurrent-client processor (cob style) has its own copy of the catch block.
TEST_CASE("t_cpp_generator reports an undeclared async handler exception as INTERNAL_ERROR", "[functional]")
{
    string path = join_path(source_dir(), "test_undeclared_exception.thrift");
    string name = "test_undeclared_exception";
    map<string, string> parsed_options = {{"cob_style", ""}};
    string option_string = "";

    std::unique_ptr<t_program> program(new t_program(path, name));
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "cpp", parsed_options, option_string));
    REQUIRE(gen != nullptr);
    REQUIRE_NOTHROW(gen->generate_program());

    string generated = read_file("gen-cpp/Undeclared.cpp");
    REQUIRE(!generated.empty());
    REQUIRE(generated.find("TApplicationException x(e.what());") == string::npos);
    REQUIRE(generated.find("TApplicationException::INTERNAL_ERROR, e.what());") != string::npos);
}
