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

#include "../cpp/t_cpp_generator_test_utils.h"

#include <thrift/platform.h>

#include <cstdio>
#include <fstream>
#include <memory>

using std::map;
using std::string;
using cpp_generator_test_utils::parse_thrift_for_test;
using cpp_generator_test_utils::read_file;

namespace {

// The IDL and the generated code live in a directory of this test's own, so the
// tests neither overwrite nor delete files they did not write.
const string test_dir = "t_java_generator_message_field_tests.out";
const string thrift_path = test_dir + "/test_java_message_field.thrift";
const string generated_dir = test_dir + "/gen-java";
const string generated_path = generated_dir + "/E.java";

void remove_test_files() {
    std::remove(generated_path.c_str());
    std::remove(generated_dir.c_str());
    std::remove(thrift_path.c_str());
    std::remove(test_dir.c_str());
}

// Generates "exception E { 1: <type> <name> }", after the IDL in prelude, with the given
// generator options and returns what generate_program threw, or an empty string if it did not
// throw. The generated file, if any, is at generated_path until remove_test_files().
string generate_exception_with_message_field(const string& type,
                                             const map<string, string>& parsed_options = {},
                                             const string& prelude = "",
                                             const string& name = "message") {
    remove_test_files();
    MKDIR(test_dir.c_str());
    {
        std::ofstream thrift_file(thrift_path, std::ios::binary);
        thrift_file << prelude << "exception E { 1: " << type << " " << name << " }\n";
    }

    std::unique_ptr<t_program> program(new t_program(thrift_path, "test_java_message_field"));
    program->set_out_path(test_dir, false);
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "java", parsed_options, ""));
    REQUIRE(gen != nullptr);

    string error;
    try {
        gen->generate_program();
    } catch (const string& e) {
        error = e;
    }
    return error;
}

} // namespace

// THRIFT-6522: a non-string field named "message" generates a getMessage() getter that
// cannot override Throwable.getMessage(), so the output never compiled.
TEST_CASE("t_java_generator rejects a non-string exception field named message", "[functional]")
{
    for (const char* type : {"i32", "list<string>", "binary"}) {
        INFO(type);
        const string error = generate_exception_with_message_field(type);
        REQUIRE(error.find("exception E") != string::npos);
        REQUIRE(error.find("field 'message'") != string::npos);
        remove_test_files();
    }
}

TEST_CASE("t_java_generator accepts a string or bool exception field named message", "[functional]")
{
    // Without option_type, an optional string field still gets a String getter.
    for (const char* type : {"string", "bool", "optional string"}) {
        INFO(type);
        REQUIRE(generate_exception_with_message_field(type).empty());
        REQUIRE(!read_file(generated_path).empty());
        remove_test_files();
    }
}

// The check looks through typedefs to the type the getter returns.
TEST_CASE("t_java_generator accepts a typedef of string or bool as the message field",
          "[functional]")
{
    for (const char* type : {"string", "bool"}) {
        INFO(type);
        const string prelude = string("typedef ") + type + " Alias\n";
        REQUIRE(generate_exception_with_message_field("Alias", {}, prelude).empty());
        REQUIRE(!read_file(generated_path).empty());
        remove_test_files();
    }
}

// With option_type, the getter of an optional field returns Option<String> or
// Optional<String>, which cannot override Throwable.getMessage() either.
TEST_CASE("t_java_generator rejects an optional message field with option_type", "[functional]")
{
    for (const char* option_type : {"", "jdk8"}) {
        INFO(option_type);
        const map<string, string> options = {{"option_type", option_type}};
        const string error = generate_exception_with_message_field("optional string", options);
        REQUIRE(error.find("exception E") != string::npos);
        REQUIRE(error.find("optional field 'message'") != string::npos);
        remove_test_files();
    }
}

TEST_CASE("t_java_generator accepts a message field with option_type unless it is optional",
          "[functional]")
{
    const map<string, string> options = {{"option_type", "jdk8"}};
    for (const char* type : {"string", "required string", "optional bool"}) {
        INFO(type);
        REQUIRE(generate_exception_with_message_field(type, options).empty());
        REQUIRE(!read_file(generated_path).empty());
        remove_test_files();
    }
}

// The check goes by the getter name: "Message" also generates getMessage(), while with
// java:nocamel "message" generates get_message(), which does not clash.
TEST_CASE("t_java_generator checks the getter name of the message field", "[functional]")
{
    const string error = generate_exception_with_message_field("i32", {}, "", "Message");
    REQUIRE(error.find("field 'Message'") != string::npos);
    remove_test_files();

    REQUIRE(generate_exception_with_message_field("i32", {{"nocamel", ""}}).empty());
    const string generated = read_file(generated_path);
    REQUIRE(generated.find("get_message()") != string::npos);
    REQUIRE(generated.find("int getMessage()") == string::npos);
    remove_test_files();
}
