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

#include <cstdio>
#include <fstream>
#include <memory>

using std::map;
using std::string;
using cpp_generator_test_utils::parse_thrift_for_test;
using cpp_generator_test_utils::read_file;

namespace {

string generate_union(const string& name, const string& option) {
  const string thrift_path = name + ".thrift";
  {
    std::ofstream thrift_file(thrift_path, std::ios::binary);
    thrift_file << "struct Inner {\n"
                   "  1: i32 value\n"
                   "}\n"
                   "union Choice {\n"
                   "  1: Inner inner\n"
                   "  2: list<Inner> inners\n"
                   "  3: map<string, set<i32>> index\n"
                   "  4: i32 number\n"
                   "}\n";
  }

  map<string, string> parsed_options;
  if (!option.empty()) {
    parsed_options[option] = "";
  }
  std::unique_ptr<t_program> program(new t_program(thrift_path, name));
  parse_thrift_for_test(program.get());

  std::unique_ptr<t_generator> gen(
      t_generator_registry::get_generator(program.get(), "java", parsed_options, ""));
  REQUIRE(gen != nullptr);
  REQUIRE_NOTHROW(gen->generate_program());

  std::remove(thrift_path.c_str());
  return read_file("gen-java/Choice.java");
}

} // namespace

// THRIFT-5141: the local that a union read method declares must be initialized before the
// reuse_objects null check reads it, or the generated code does not compile.
TEST_CASE("t_java_generator initializes union read locals with reuse_objects", "[functional]")
{
  const string content = generate_union("test_union_reuse", "reuse_objects");
  REQUIRE(!content.empty());
  // standardSchemeReadValue and tupleSchemeReadValue
  for (const string decl : {"Inner inner = null;", "java.util.List<Inner> inners = null;",
                            "java.util.Map<java.lang.String,java.util.Set<java.lang.Integer>> index = null;"}) {
    size_t first = content.find(decl);
    REQUIRE(first != string::npos);
    REQUIRE(content.find(decl, first + 1) != string::npos);
  }
  // primitives never get the null initializer
  REQUIRE(content.find("java.lang.Integer number = null;") == string::npos);
}

TEST_CASE("t_java_generator leaves union read locals uninitialized by default", "[functional]")
{
  const string content = generate_union("test_union_default", "");
  REQUIRE(!content.empty());
  REQUIRE(content.find("Inner inner;") != string::npos);
  REQUIRE(content.find("inner = null;") == string::npos);
}
