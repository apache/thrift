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
using Catch::Matchers::Contains;
using cpp_generator_test_utils::parse_thrift_for_test;
using cpp_generator_test_utils::read_file;

static void parse_idl(t_program& program, const string& source)
{
    std::ofstream(program.get_path()) << source;
    parse_thrift_for_test(&program);
    std::remove(program.get_path().c_str());
}

static void generate_zeitwerk(const string& name, const string& source, t_program* included = nullptr,
                              bool recursive = true)
{
    t_program program(name + ".thrift", name);
    parse_idl(program, source);
    program.set_recursive(recursive);
    if (included) {
        program.add_include(included);
    }
    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(&program, "rb", {{"zeitwerk", ""}}, ""));
    REQUIRE(gen != nullptr);
    gen->generate_program();
}

TEST_CASE("t_rb_generator writes one Zeitwerk file per type without requires", "[functional]")
{
    const string dir = "gen-rb/shop/api/";
    const string types = dir + "hive-metastore_types.rb";
    const string constants = "gen-rb/shop/api.rb";
    std::remove(constants.c_str());
    std::remove(types.c_str());
    generate_zeitwerk("hive-metastore",
                      "namespace rb Shop.Api\n"
                      "enum Color { RED }\n"
                      "struct HTTPRequest {}\n"
                      "union Choice { 1: i32 id }\n"
                      "exception NotFound {}\n"
                      "service Catalog {}\n"
                      "const i32 LIMIT = 7\n");
    REQUIRE_FALSE(std::ifstream(types).good());
    for (string file : {"color", "h_t_t_p_request", "choice", "not_found", "catalog"}) {
        INFO(file);
        const string body = read_file(dir + file + ".rb");
        REQUIRE_FALSE(body.empty());
        REQUIRE(body.find("require ") == string::npos);
    }
    REQUIRE_FALSE(read_file(constants).empty());
    std::remove(constants.c_str());
    generate_zeitwerk("shop", "namespace rb Shop.Api\nstruct ShopTypes {}\nstruct ShopConstants {}\n");
    REQUIRE_FALSE(std::ifstream(constants).good());
    REQUIRE(read_file(dir + "shop_types.rb").find("class ShopTypes\n") != string::npos);
    REQUIRE(read_file(dir + "shop_constants.rb").find("class ShopConstants\n") != string::npos);
}

TEST_CASE("t_rb_generator checks Zeitwerk requirements and Ruby names", "[functional]")
{
    REQUIRE_THROWS_WITH(generate_zeitwerk("shop", "namespace rb Shop\nstruct Item {}", nullptr, false),
                        Contains("requires --recurse"));
    REQUIRE_THROWS_WITH(generate_zeitwerk("shop", "struct Item {}"), Contains("requires namespace rb"));
    REQUIRE_THROWS_WITH(generate_zeitwerk("shop", "namespace rb Shop\nstruct _Foo {}"),
                        Contains("invalid Ruby constant _Foo"));
    REQUIRE_THROWS_WITH(generate_zeitwerk("shop", "namespace rb Shop\nservice Catalog { void _ping() }"),
                        Contains("invalid Ruby constant _ping_args"));
}

TEST_CASE("t_rb_generator rejects Zeitwerk collisions before writing", "[functional]")
{
    string source = "namespace rb Invalid\n";
    string error;
    t_program included("base.thrift", "base");
    string base = "namespace rb Invalid\nstruct Sentinel {}\n";
    SECTION("shared constant") {
        base += "const i32 Limit = 1";
        source += "const i32 limit = 2";
        error = "constant collision: Invalid::Limit";
    }
    SECTION("constant and type") {
        source += "const i32 sentinel = 7";
        error = "constant collision: Invalid::Sentinel";
    }
    SECTION("constant and namespace") {
        source = "namespace rb Invalid.Api\nstruct Item {}";
        base += "const i32 Api = 1";
        error = "constant collision: Invalid::Api";
    }
    SECTION("type and namespace path") {
        source = "namespace rb Invalid.AB\nconst i32 LIMIT = 1";
        base += "struct A_b {}";
        error = "collision: invalid/a_b.rb";
    }
    SECTION("included type") {
        base += "struct AB {}";
        source += "struct A_b {}";
        error = "collision: invalid/a_b.rb";
    }
    SECTION("incompatible inflections across namespaces") {
        source = "namespace rb Other\nstruct A_b {}";
        base += "struct AB {}";
        error = "inflector conflict: a_b maps to both A_b and AB";
    }
    SECTION("incompatible inflections for a namespace and a type") {
        source = "namespace rb Other.AB\nstruct Item {}";
        base += "struct A_b {}";
        error = "inflector conflict: a_b maps to both AB and A_b";
    }
    SECTION("service") {
        source += "struct A_b {} service AB {}";
        error = "collision: invalid/a_b.rb";
    }
    parse_idl(included, base);
    const string sentinel = "gen-rb/invalid/sentinel.rb";
    std::remove(sentinel.c_str());
    REQUIRE_THROWS_WITH(generate_zeitwerk("shop", source, &included), Contains(error));
    REQUIRE_FALSE(std::ifstream(sentinel).good());
}

TEST_CASE("t_rb_generator rejects struct defaults in Zeitwerk reference cycles", "[functional]")
{
    const string source = "namespace rb Invalid\nstruct Item { 1: list<Order> orders }\n"
                          "typedef Item Alias\nstruct Box { 1: Item item }\nstruct Order { 1: ";
    REQUIRE_THROWS_WITH(generate_zeitwerk("shop", source + "Item featured = {} }\nconst Item FIRST = {}"),
                        Contains("Order.featured"));
    for (string field : {"Item featured = {}", "Alias featured = {}", "list<Item> featured = [{}]",
                         "set<Item> featured = [{}]", "map<i32, Item> featured = {1: {}}",
                         "map<Item, i32> featured = {{}: 1}", "Box featured = {\"item\": {}}"}) {
        INFO(field);
        REQUIRE_THROWS_WITH(generate_zeitwerk("shop", source + field + " }"),
                            Contains("Order.featured") && Contains("Item -> Order"));
    }
}

TEST_CASE("t_rb_generator emits bare marker for CRLF blank RDoc lines", "[functional]")
{
    const string thrift_path = "test_rdoc_crlf.thrift";
    const string thrift_source =
        "/**\r\n"
        " * first line\r\n"
        " *\r\n"
        " * second line\r\n"
        " */\r\n"
        "struct Example {\r\n"
        "  1: string value\r\n"
        "}\r\n";

    {
        std::ofstream thrift_file(thrift_path, std::ios::binary);
        REQUIRE(thrift_file.is_open());
        thrift_file << thrift_source;
    }

    map<string, string> parsed_options;
    std::unique_ptr<t_program> program(new t_program(thrift_path, "test_rdoc_crlf"));
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "rb", parsed_options, ""));
    REQUIRE(gen != nullptr);
    REQUIRE_NOTHROW(gen->generate_program());

    const string generated_content = read_file("gen-rb/test_rdoc_crlf_types.rb");
    REQUIRE(!generated_content.empty());
    REQUIRE(generated_content.find("\r") == string::npos);
    REQUIRE(generated_content.rfind("# frozen_string_literal: true\n", 0) == 0);
    REQUIRE(generated_content.find("# first line\n#\n# second line\n") != string::npos);

    std::remove(thrift_path.c_str());
}

TEST_CASE("t_rb_generator uses suffixed field id constants to avoid FIELDS collisions", "[functional]")
{
    const string thrift_path = "test_field_id_conflict.thrift";
    const string thrift_source =
        "struct Example {\n"
        "  1: string fields\n"
        "}\n";

    {
        std::ofstream thrift_file(thrift_path, std::ios::binary);
        REQUIRE(thrift_file.is_open());
        thrift_file << thrift_source;
    }

    map<string, string> parsed_options;
    std::unique_ptr<t_program> program(new t_program(thrift_path, "test_field_id_conflict"));
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "rb", parsed_options, ""));
    REQUIRE(gen != nullptr);
    REQUIRE_NOTHROW(gen->generate_program());

    const string generated_content = read_file("gen-rb/test_field_id_conflict_types.rb");
    REQUIRE(!generated_content.empty());
    REQUIRE(generated_content.find("FIELDS_FIELD_ID = 1") != string::npos);
    REQUIRE(generated_content.find("FIELDS_FIELD_ID => {type: ::Thrift::Types::STRING, name: \"fields\"},")
            != string::npos);
    REQUIRE(generated_content.find("FIELDS = 1") == string::npos);
    REQUIRE(generated_content.find("FIELDS => {type: ::Thrift::Types::STRING, name: \"fields\"},")
            == string::npos);

    std::remove(thrift_path.c_str());
}

TEST_CASE("t_rb_generator formats service classes, call parentheses, and positional arguments",
          "[functional]")
{
    const string thrift_path = "test_service_arguments.thrift";
    const string thrift_source =
        "service EmptyService {\n"
        "}\n"
        "service PingService {\n"
        "  oneway void ping(1: i32 n)\n"
        "  i32 pong()\n"
        "  void noop()\n"
        "}\n";

    {
        std::ofstream thrift_file(thrift_path, std::ios::binary);
        REQUIRE(thrift_file.is_open());
        thrift_file << thrift_source;
    }

    map<string, string> parsed_options;
    std::unique_ptr<t_program> program(new t_program(thrift_path, "test_service_arguments"));
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "rb", parsed_options, ""));
    REQUIRE(gen != nullptr);
    REQUIRE_NOTHROW(gen->generate_program());

    const string service = read_file("gen-rb/ping_service.rb");
    const string expected_empty_result =
        "  class Ping_result\n"
        "    include ::Thrift::Struct, ::Thrift::Struct_Union\n"
        "\n"
        "    FIELDS";
    const string expected_argument_method =
        "    def ping(n)\n"
        "      send_ping(n)\n"
        "    end\n";
    const string expected_no_argument_method =
        "    def pong\n"
        "      send_pong\n"
        "      recv_pong\n"
        "    end\n";
    const string expected_no_argument_receive =
        "    def recv_pong\n"
        "      fname, mtype, rseqid = receive_message_begin\n";
    REQUIRE(service.find(expected_argument_method) != string::npos);
    REQUIRE(service.find("send_oneway_message(\"ping\", Ping_args, {n: n})") != string::npos);
    REQUIRE(service.find(expected_no_argument_method) != string::npos);
    REQUIRE(service.find("    def send_pong\n") != string::npos);
    REQUIRE(service.find(expected_no_argument_receive) != string::npos);
    REQUIRE(service.find("def recv_noop\n"
                         "      fname, mtype, rseqid = receive_message_begin\n"
                         "      validate_message_begin(fname, mtype, rseqid, \"noop\")\n"
                         "      receive_message(Noop_result)\n"
                         "      nil\n"
                         "    end")
            != string::npos);
    REQUIRE(service.find("def process_pong(seqid, iprot, oprot)\n"
                         "      read_args(iprot, Pong_args)\n"
                         "      result = Pong_result.new")
            != string::npos);
    REQUIRE(service.find("      result.success = @handler.pong\n") != string::npos);
    REQUIRE(service.find(expected_empty_result) != string::npos);
    REQUIRE(service.find("\n\n  end\n") == string::npos);

    const string empty_service = read_file("gen-rb/empty_service.rb");
    REQUIRE(!empty_service.empty());
    REQUIRE(empty_service.find("\n\n  end\n") == string::npos);

    std::remove(thrift_path.c_str());
}

TEST_CASE("t_rb_generator formats multiline Ruby literals, calls, and field metadata", "[functional]")
{
    const string thrift_path = "test_multiline_layout.thrift";
    const string thrift_source =
        "struct Item {\n"
        "  1: string value\n"
        "}\n"
        "union Choice {\n"
        "  1: string value\n"
        "}\n"
        "const Item ITEM = {\"value\": \"one\"}\n"
        "const set<i32> IDS = [1, 2]\n"
        "struct Defaults {\n"
        "  1: list<i32> values = [1, 2]\n"
        "}\n";

    {
        std::ofstream thrift_file(thrift_path, std::ios::binary);
        REQUIRE(thrift_file.is_open());
        thrift_file << thrift_source;
    }

    map<string, string> parsed_options;
    std::unique_ptr<t_program> program(new t_program(thrift_path, "test_multiline_layout"));
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "rb", parsed_options, ""));
    REQUIRE(gen != nullptr);
    REQUIRE_NOTHROW(gen->generate_program());

    const string constants = read_file("gen-rb/test_multiline_layout_constants.rb");
    const string expected_item_constant =
        "ITEM = ::Item.new({\n"
        "  \"value\" => \"one\",\n"
        "})";
    const string expected_set_constant =
        "IDS = Set.new([\n"
        "  1,\n"
        "  2,\n"
        "])";
    REQUIRE(constants.find(expected_item_constant) != string::npos);
    REQUIRE(constants.find(expected_set_constant) != string::npos);

    const string types = read_file("gen-rb/test_multiline_layout_types.rb");
    const string expected_struct =
        "class Item\n"
        "  include ::Thrift::Struct, ::Thrift::Struct_Union\n"
        "\n";
    const string expected_union =
        "class Choice < ::Thrift::Union\n"
        "  include ::Thrift::Struct_Union\n"
        "\n";
    const string expected_field_metadata =
        "    VALUES_FIELD_ID => {\n"
        "      type: ::Thrift::Types::LIST,\n";
    const string expected_default =
        "      default: [\n"
        "        1,\n"
        "        2,\n"
        "      ],\n";
    REQUIRE(types.find(expected_struct) != string::npos);
    REQUIRE(types.find(expected_union) != string::npos);
    REQUIRE(types.find(expected_field_metadata) != string::npos);
    REQUIRE(types.find(expected_default) != string::npos);

    std::remove(thrift_path.c_str());
}

TEST_CASE("t_rb_generator renders container constants named as values", "[functional]")
{
    t_program program("test_named_containers.thrift", "test_named_containers");
    parse_idl(program,
              "const list<i32> NUMS = [1, 2]\n"
              "const list<i32> MORE = NUMS\n"
              "const set<string> TAGS = [\"a\"]\n"
              "const map<string, i32> COUNTS = {\"x\": 3}\n"
              "struct Item {\n"
              "  1: list<i32> nums = NUMS\n"
              "  2: set<string> tags = TAGS\n"
              "  3: map<string, i32> counts = COUNTS\n"
              "}\n");
    std::unique_ptr<t_generator> gen(t_generator_registry::get_generator(&program, "rb", {}, ""));
    REQUIRE(gen != nullptr);
    gen->generate_program();

    const string constants = read_file("gen-rb/test_named_containers_constants.rb");
    REQUIRE_THAT(constants, Contains("MORE = [\n  1,\n  2,\n]"));
    const string types = read_file("gen-rb/test_named_containers_types.rb");
    REQUIRE_THAT(types, Contains("default: [\n        1,\n        2,\n      ],"));
    REQUIRE_THAT(types, Contains("default: Set.new([\n        \"a\",\n      ]),"));
    REQUIRE_THAT(types, Contains("default: {\n        \"x\" => 3,\n      },"));
}

TEST_CASE("t_rb_generator capitalizes a lowercase parent service in Client and Processor superclasses",
          "[functional]")
{
    const string thrift_path = "test_lowercase_extends.thrift";
    const string thrift_source =
        "namespace rb Shop.Base\n"
        "service baseService {\n"
        "  void ping()\n"
        "}\n"
        "service Catalog extends baseService {\n"
        "  void browse()\n"
        "}\n";

    {
        std::ofstream thrift_file(thrift_path, std::ios::binary);
        REQUIRE(thrift_file.is_open());
        thrift_file << thrift_source;
    }

    map<string, string> parsed_options;
    std::unique_ptr<t_program> program(new t_program(thrift_path, "test_lowercase_extends"));
    parse_thrift_for_test(program.get());

    std::unique_ptr<t_generator> gen(
        t_generator_registry::get_generator(program.get(), "rb", parsed_options, ""));
    REQUIRE(gen != nullptr);
    REQUIRE_NOTHROW(gen->generate_program());

    const string base = read_file("gen-rb/base_service.rb");
    REQUIRE(base.find("module BaseService\n") != string::npos);

    const string catalog = read_file("gen-rb/catalog.rb");
    REQUIRE(catalog.find("require \"base_service\"\n") != string::npos);
    REQUIRE(catalog.find("class Client < ::Shop::Base::BaseService::Client\n") != string::npos);
    REQUIRE(catalog.find("class Processor < ::Shop::Base::BaseService::Processor\n")
            != string::npos);

    std::remove(thrift_path.c_str());
}
