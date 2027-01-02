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

#include "t_cpp_generator_test_utils.h"

using std::string;
using std::map;
using cpp_generator_test_utils::read_file;
using cpp_generator_test_utils::source_dir;
using cpp_generator_test_utils::join_path;
using cpp_generator_test_utils::parse_thrift_for_test;

// THRIFT-6502: a reply that carries both a success value and a declared exception raises the
// exception, so every recv_ checks the exceptions before the success field. The sync, concurrent
// and cob clients each get their own copy of the recv code.
TEST_CASE("t_cpp_generator checks declared exceptions before success in client recv", "[functional]")
{
    string path = join_path(source_dir(), "test_client_exception_order.thrift");
    string name = "test_client_exception_order";
    map<string, string> parsed_options;
    parsed_options["cob_style"] = "";
    string option_string = "cob_style";

    std::unique_ptr<t_program> program(new t_program(path, name));
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "cpp", parsed_options, option_string));
    REQUIRE(gen != nullptr);
    REQUIRE_NOTHROW(gen->generate_program());

    string generated = read_file("gen-cpp/Svc.cpp");
    REQUIRE(!generated.empty());

    // get (primitive success) and items (complex success) in the sync, concurrent and cob clients.
    size_t checked = 0;
    for (size_t pos = generated.find("if (result.__isset.oops)"); pos != string::npos;
         pos = generated.find("if (result.__isset.oops)", pos + 1)) {
        size_t start = generated.rfind("result.read(", pos);
        REQUIRE(start != string::npos);
        // No success test between reading the reply and the exception test.
        REQUIRE(generated.substr(start, pos - start).find("result.__isset.success") == string::npos);
        ++checked;
    }
    // 3 functions x (sync + concurrent + cob) = 9 recv bodies.
    REQUIRE(checked == 9);
}
