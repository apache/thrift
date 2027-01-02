/*
 * Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements. See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership. The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License. You may obtain a copy of the License at
 *
 *   http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied. See the License for the
 * specific language governing permissions and limitations
 * under the License.
 */

#include <algorithm>
#include <cctype>
#include <cmath>
#include <cstdlib>
#include <functional>
#include <iomanip>
#include <iostream>
#include <iterator>
#include <limits>
#include <locale>
#include <map>
#include <set>
#include <sstream>
#include <string>
#include <vector>

#include "thrift/generate/t_generator.h"
#include "thrift/parse/t_enum.h"
#include "thrift/parse/t_field.h"
#include "thrift/parse/t_function.h"
#include "thrift/parse/t_program.h"
#include "thrift/parse/t_service.h"
#include "thrift/parse/t_struct.h"
#include "thrift/parse/t_type.h"
#include "thrift/platform.h"

using std::map;
using std::ofstream;
using std::ostringstream;
using std::set;
using std::string;
using std::vector;

static const string CLIENT_RESULT_STRUCT_SUFFIX("ClientResult");
static const string RESULT_STRUCT_SUFFIX("Result");

// Keep in sync with Zig std.zig.tokenizer Token.keywords for target Zig 0.17.x.
static const string ZIG_RESERVED_WORDS[] = {
    "addrspace",   "align",       "allowzero",  "and",       "anyframe",   "anytype",    "asm",
    "break",       "callconv",    "catch",      "comptime",  "const",      "continue",   "defer",
    "else",        "enum",        "errdefer",   "error",     "export",     "extern",     "fn",
    "for",         "if",          "inline",     "linksection", "noalias",  "noinline",   "nosuspend",
    "opaque",      "or",          "orelse",     "packed",    "pub",        "resume",     "return",
    "struct",      "suspend",     "switch",     "test",      "threadlocal", "try",       "union",
    "unreachable", "var",         "volatile",   "while",
};

static bool is_union(t_type* ttype) {
  return ttype->is_struct() && ((t_struct*)ttype)->is_union();
}

// The generated code starts all names that are not part of its API with this prefix, so that they
// cannot clash with names from the IDL: locals, parameters, captures, private members and types.
static const string ZIG_INTERNAL_PREFIX("__");

// API of the generated structs, unions and enums. Fields and enum values cannot have these names.
static const string ZIG_MEMBER_NAMES[] = {
    "TApplicationException",
    "_unknown",
    "allocator",
    "clone",
    "deinit",
    "eql",
    "format",
    "hash",
    "init",
    "initDefault",
    "readFromProtocol",
    "writeToProtocol",
};

// Names that declarations, service methods and their parameters cannot have: the imports, `self`,
// and the functions of all generated types.
static const string ZIG_DECLARATION_NAMES[] = {
    "clone",
    "const_value",
    "deinit",
    "eql",
    "format",
    "get",
    "hash",
    "init",
    "initDefault",
    "initFromMethodResult",
    "interface",
    "readFromProtocol",
    "self",
    "std",
    "thrift",
    "unwrapError",
    "writeToProtocol",
};

const set<string> ZIG_RESERVED_WORDS_SET(ZIG_RESERVED_WORDS,
                                       ZIG_RESERVED_WORDS
                                           + sizeof(ZIG_RESERVED_WORDS)
                                                 / sizeof(ZIG_RESERVED_WORDS[0]));

const set<string> ZIG_MEMBER_NAMES_SET(std::begin(ZIG_MEMBER_NAMES), std::end(ZIG_MEMBER_NAMES));

// Names Zig 0.17 rejects in declarations, parameters, and captures because they
// shadow a primitive. Struct and union fields may keep these names; parameters
// and captures are suffixed so `|type|` is not emitted.
// Keep in sync with Zig 0.17.x primitive identifiers, including iN/uN.
static const string ZIG_PRIMITIVE_NAMES[] = {
    "anyerror",       "anyopaque",     "bool",           "c_char",         "c_int",
    "c_long",         "c_longdouble",  "c_longlong",     "c_short",        "c_uint",
    "c_ulong",        "c_ulonglong",   "c_ushort",       "comptime_float", "comptime_int",
    "f16",            "f32",           "f64",            "f80",            "f128",
    "false",          "isize",         "noreturn",       "null",           "true",
    "type",           "undefined",     "usize",          "void",
};

const set<string> ZIG_PRIMITIVE_NAMES_SET(
    ZIG_PRIMITIVE_NAMES,
    ZIG_PRIMITIVE_NAMES + sizeof(ZIG_PRIMITIVE_NAMES) / sizeof(ZIG_PRIMITIVE_NAMES[0]));

bool is_zig_integer_primitive_name(const string& name) {
  if (name.size() < 2 || (name[0] != 'i' && name[0] != 'u')) {
    return false;
  }
  for (size_t i = 1; i < name.size(); ++i) {
    if (!std::isdigit(static_cast<unsigned char>(name[i]))) {
      return false;
    }
  }
  return true;
}

bool is_zig_primitive_name(const string& name) {
  return ZIG_PRIMITIVE_NAMES_SET.find(name) != ZIG_PRIMITIVE_NAMES_SET.end()
         || is_zig_integer_primitive_name(name);
}

class t_zig_generator : public t_generator {
public:
  t_zig_generator(t_program* program, const std::map<std::string, std::string>&, const std::string&)
    : t_generator(program), const_block_label_id_(0) {
    out_dir_base_ = "gen-zig";

    // Zig rejects control characters in string literals. Other bytes can stay as they are.
    static const char HEX[] = "0123456789abcdef";
    for (int c = 0; c < 0x80; c = c == 0x1f ? 0x7f : c + 1) {
      // emplace keeps the escapes that the base class defines, such as \n
      escape_.emplace(static_cast<char>(c), string("\\x") + HEX[c >> 4] + HEX[c & 0xf]);
    }
  }

  /**
   * Init and close methods
   */

  void init_generator() override;
  void close_generator() override;
  std::string display_name() const override;

  /**
   * Program-level generation functions
   */

  void generate_typedef(t_typedef* ttypedef) override;
  void generate_enum(t_enum* tenum) override;
  void generate_const(t_const* tconst) override;
  void generate_struct(t_struct* tstruct) override;
  void generate_xception(t_struct* txception) override;
  void generate_service(t_service* tservice) override;

private:
  // struct type
  // T_REGULAR: user-defined struct in the IDL
  // T_ARGS: struct used to hold all service-call parameters
  // T_RESULT: struct used to hold all service-call returns and exceptions
  // T_EXCEPTION: user-defined exception in the IDL
  enum e_struct_type { T_REGULAR, T_ARGS, T_RESULT, T_EXCEPTION };

  // Directory to which generated code is written.
  string gen_dir_;

  // Monotonic counter for unique block labels in generated const expressions.
  int const_block_label_id_;

  // Parameters and declared exceptions of the services. `&` has no effect on them.
  set<const t_field*> service_fields_;

  // File to which generated code is written.
  ofstream_with_content_based_conditional_update f_gen_;

  // Write the common compiler attributes and module includes to the top of the auto-generated file.
  void render_attributes_and_includes();

  // Create the of zig modules referenced by this one
  void collect_includes(const t_program* program, set<const t_program*>& modules);

  // Write a simple zig const value (ie. `pub const FOO: foo...`).
  void render_const_value(const string& name, t_type* ttype, t_const_value* tvalue);

  // Write a constant list, set, map or struct. These constants require allocation and cannot be
  // defined using a 'pub const'. As a result, I create a holder struct with a single `const_value`
  // method that returns the initialized instance.
  void render_const_value_holder(const string& name, t_type* ttype, t_const_value* tvalue);

  // Write the actual const value expression (always in an allocator context).
  void render_const_value(t_type* ttype, t_const_value* tvalue);

  // Write a const struct (returned from `const_value` method).
  // The rendered expression is an error union, so callers have to prefix it with `try`.
  void render_const_struct(t_type* ttype, t_const_value* tvalue);

  // Renders a union literal with the single field set in the constant.
  void render_const_union(t_type* ttype, t_const_value* tvalue);

  // Returns the member of a struct or union that a constant map key names.
  t_field* find_const_struct_field(t_struct* tstruct, t_const_value* key);

  // Returns true when the rendered constant refers to the allocator.
  bool const_value_uses_allocator(t_type* ttype, t_const_value* tvalue);

  // Renders a double constant as a Zig float literal that reads back as the same value.
  string render_double_literal(t_const_value* tvalue);

  // Write a const list (returned from `const_value` method).
  void render_const_list(t_type* ttype, t_const_value* tvalue);

  // Declare the variable that a const list, set or map is built in.
  void render_const_container_var(t_type* ttype, const string& var_name, bool is_empty);

  // Write a const set (returned from `const_value` method).
  void render_const_set(t_type* ttype, t_const_value* tvalue);

  // Write a const map (returned from `const_value` method).
  void render_const_map(t_type* ttype, t_const_value* tvalue);

  // Write the constant value of a struct or union field, in a Box if the field is a reference.
  void render_const_field_value(t_field* field, t_const_value* tvalue);

  // Returns a unique block label for nested const initialization expressions.
  string next_const_block_label();

  // Returns a unique temporary variable name for const initialization expressions.
  // Renders a variable that owns the value and frees it if a later step fails. Returns its name.
  string render_const_owner(const string& zig_type, const std::function<void()>& render_value);

  // Renders a call that moves the values into a container.
  void render_const_insert(const string& call,
                           const vector<std::pair<t_type*, t_const_value*>>& args);

  string next_const_var_name();

  // Resets block label generation for a new const holder.
  void reset_const_block_labels();

  // Write the zig representation of a thrift struct to the generated file. Set `struct_type` to
  // `T_ARGS` if rendering the struct used to pack arguments for a service call. When `struct_type`
  // is `T_ARGS` all fields are required.
  void render_struct(const string& struct_name,
                     t_struct* tstruct,
                     t_zig_generator::e_struct_type struct_type);

  // Returns whether the field owns its value through a pointer, a thrift.Box. This is the case for
  // members of structs, unions and exceptions that are marked with `&` in the IDL.
  bool is_boxed(t_field* tfield);

  // The type of a member in the generated code, without the `?` of optional ones.
  string field_zig_type(t_field* tfield);

  // The requiredness of a member in the generated code. A reference is null when it is not set
  // unless it is required, so one with the default requiredness is treated as optional.
  t_field::e_req field_req(t_field* tfield);

  // Returns whether the member requires memory management.
  bool field_requires_alloc(t_field* tfield);

  // Throws if the program or a file it includes declares a type whose values cannot exist: because
  // it contains itself by value, which would give it an infinite size, or because each value always
  // holds another one. Containers and unions end the second kind of cycle, containers and
  // references the first. Must run before anything else that walks through the members of types.
  void reject_endless_types();

  // Returns the struct that closes a cycle of members for which `follow` returns true, or null.
  // `done` collects the structs that are known not to lead to one.
  t_struct* find_cycle(t_struct* tstruct,
                       const std::function<bool(t_struct*, t_field*)>& follow,
                       set<t_struct*>& active,
                       set<t_struct*>& done);

  // Returns true if the given struct requires to allocate memory for it's members
  bool struct_requires_alloc(t_struct* tstruct);

  // Returns if the type requires memory management, e.g. strings, maps, etc.
  bool type_requires_alloc(t_type* ttype);

  // Write the comment block preceding a type.
  void render_type_comment(const string& struct_name);

  // Writes the implementation of a struct, includes init/deinit methods, read and write
  // from protocols, utility functions (eq, ord, hash, etc).
  void render_struct_impl(const string& struct_name,
                          t_struct* tstruct,
                          t_zig_generator::e_struct_type struct_type);

  // Generates the init and deinit function for a struct
  void render_struct_lifecycle_functions(const string& struct_name,
                                         t_struct* tstruct,
                                         t_zig_generator::e_struct_type struct_type);

  // Generates the default assignment for values inside a struct during instantiation
  void render_struct_default_values(t_struct* tstruct, t_zig_generator::e_struct_type struct_type);

  // Generates default field assignments for a variable (used by initDefault).
  void render_struct_default_assignments(t_struct* tstruct,
                                         t_zig_generator::e_struct_type struct_type,
                                         const string& var_name);

  // Returns true when an InitArgs field may be omitted (optional IDL field or has IDL default).
  bool field_is_optional_in_init_args(t_field* field);

  // Returns true when the default value expression for a field requires try.
  bool field_default_value_needs_try(t_field* field, e_struct_type struct_type);

  // Returns true when initDefault uses the allocator parameter.
  bool struct_init_default_uses_allocator(t_struct* tstruct, e_struct_type struct_type);

  // Renders the RHS of a field default value assignment.
  void render_field_default_value_rhs(t_field* field, e_struct_type struct_type);

  // Renders the nested InitArgs struct for manual construction.
  void render_struct_init_args(t_struct* tstruct, e_struct_type struct_type);

  // Renders pub fn init(allocator, args: InitArgs).
  void render_struct_init_fn(t_struct* tstruct, e_struct_type struct_type);

  // Deinits a heap-owned default field value before init replaces it.
  void render_init_field_replace_deallocation(t_field* member);

  // Generates the call to allocate an empty struct member of type ttype
  void render_struct_member_empty_allocation(t_type* ttype);

  // Generates the default value for the given ttype. This is not a default value
  // as given through thrift, but one that allows
  void render_variable_default_value(t_type* ttype);

  void render_struct_member_equality_comparison(t_type* ttype, const string& member_name, const string& self_prefix = "self.", const string& other_prefix = "other.");

  // Returns whether the allocator was used. This us useful information so we know
  // if we need to discard the allocator parameter.
  bool render_struct_member_clone_invocation(t_type* ttype, const string& member_name, const string& self_prefix = "self.");

  void render_struct_member_deallocation(t_field* member, const string& var_name = "self");

  // Read an alloc-requiring struct field from the wire into a temporary, then replace the
  // existing field value. Reading first keeps the field valid if deserialization fails.
  void render_struct_sync_read_field_assignment(t_field* member, const string& var_name);

  // Write the function that serializes a struct to its wire representation. If `struct_type` is
  // `T_ARGS` then all fields are considered "required", if not, the default optionality is used.
  void render_struct_sync_write(t_struct* tstruct, t_zig_generator::e_struct_type struct_type);

  // Helper function that serializes a single struct field to its wire representation. Unpacks the
  // variable (since it may be optional) and serializes according to the optionality rules required
  // by `req`. Variables in auto-generated code are passed by reference. Since this function may be
  // called in contexts where the variable is *already* a reference you can set `field_var_is_ref`
  // to `true` to avoid generating an extra, unnecessary `&` that the compiler will have to
  // automatically dereference.
  void render_struct_field_sync_write(const string& field_var,
                                      bool field_var_is_ref,
                                      t_field* tfield,
                                      t_field::e_req req);

  // Write the zig function that serializes a single type (i.e. a i32 etc.) to its wire
  // representation. Variables in auto-generated code are passed by reference. Since this function
  // may be called in contexts where the variable is *already* a reference you can set
  // `type_var_is_ref` to `true` to avoid generating an extra, unnecessary `&` that the compiler
  // will have to automatically dereference.
  void render_type_sync_write(const string& type_var, bool type_var_is_ref, t_type* ttype);

  // Write the value of a struct or union field, which may be in a Box.
  void render_field_value_sync_write(const string& field_var, bool field_var_is_ref, t_field* tfield);

  // Return `true` if we need to dereference ths type when writing an element from a container.
  // Iterations on zig containers are performed as follows: `for v in &values { ... }`
  // where `v` has type `&ZIG_TYPE` All defined functions take primitives by value, so, if the
  // rendered code is calling such a function it has to dereference `v`.
  bool needs_deref_on_container_write(t_type* ttype);

  // Write the code to read bytes from the wire into the given `t_struct`. `struct_name` is the
  // actual Zig name of the `t_struct`. If `struct_type` is `T_ARGS` then all struct fields are
  // necessary. Otherwise, the field's default optionality is used.
  void render_struct_sync_read(const string& struct_name,
                               t_struct* tstruct,
                               t_zig_generator::e_struct_type struct_type);

  // Write the zig function that deserializes a single type (i.e. i32 etc.) from its wire
  // representation. Set `is_boxed` to `true` if the resulting value should be wrapped in a
  // box.
  void render_type_sync_read(t_type* ttype, bool is_boxed = false);

  // Top-level function that calls the various render functions necessary to write the zig
  // representation of a thrift union (i.e. an enum).
  void render_union(t_struct* tstruct);

  // Write the enum corresponding to the Thrift union.
  void render_union_definition(const string& union_name, t_struct* tstruct);
  void render_union_lifecycle_functions(t_struct* tstruct);

  // Write the `writeToProtocol` method for the union.
  void render_union_sync_write(const string& union_name, t_struct* tstruct);

  // Write the `readFromProtocol` method for the union.
  void render_union_sync_read(const string& union_name, t_struct* tstruct);

  // Top-level function that calls the various render functions necessary to write the zig
  // representation of a Thrift client.
  void render_sync_client(t_service* tservice);
  void render_client_result_unions(t_service* tservice);
  void render_client_result_union(t_service* tservice, t_function* tfunc);
  void render_client_result_error_union(string union_name, t_struct* exceptions);


  // Write the code to create the Thrift service sync client struct.
  void render_sync_client_fields_and_init_fn(t_service* tservice);

  // Write the code to create the `init` functions as well as other functions
  // callers would like to use on the Thrift service sync client.
  void render_sync_client_lifecycle_functions(t_service* service);

  // Top-level function that writes the code to make the Thrift service calls.
  void render_sync_client_struct(t_service* tservice);

  // Write the actual function that calls out to the remote service and processes its response.
  void render_sync_send_recv_wrapper(t_service* tservice, t_function* tfunc);

  // Renders the creation TMessageIdentifier{...} to to f_gen_
  void message_identifier_creation(const string& allocator_var,
                                   const string& name,
                                   const string& msg_type,
                                   const string& sequence_number_var);

  // Renders the creation TStructIdentifier{...} to to f_gen_
  void struct_identifier_creation(const string& allocator_var, const string& name);

  // Renders the creation TFieldIdentifier{...} to to f_gen_
  void field_identifier_creation(const string& allocator_var,
                                 const string& name,
                                 const string& field_type,
                                 const string& id_var);

  // Write the `send` functionality for a Thrift service call represented by a
  // `t_service->t_function`.
  void render_sync_send(t_service* tservice, t_function* tfunc);

  // Write the `recv` functionality for a Thrift service call represented by a
  // `t_service->t_function`. This method is only rendered if the function is *not* oneway.
  void render_sync_recv(t_service* tservice, t_function* tfunc);

  void render_sync_processor(t_service* tservice);

  void render_sync_handler_interface(t_service* tservice);
  void render_sync_processor_definition_and_impl(t_service* tservice);
  void render_sync_process_function(t_service* tservice,
                                    t_function* tfunc,
                                    const string& handler_type);
  void render_process_match_statements(t_service* tservice);
  std::vector<std::pair<t_service*, t_function*>> collect_service_functions(t_service* tservice);
  void render_service_call_structs(t_service* tservice);
  void render_service_call_args_struct(t_service* tservice, t_function* tfunc);
  void render_service_call_result_value_struct(t_service* tservice, t_function* tfunc);
  void render_service_call_result_error_union(string union_name, t_struct* exceptions);

  // Writes the result of `render_thrift_error_struct` wrapped in an error.
  void render_thrift_error(const string& error_kind, const string& error_name);

  string zig_sync_service_handler_interface_call_declaration(t_function* tfunc);

  // Return a string containing all the unpacked service call args given a service call function
  // `t_function`. Prepends the args with either `&mut self` or `&self` and includes the arg types
  // in the returned string, for example:
  // `fn foo(&mut self, field_0: String)`.
  string zig_sync_service_call_declaration(t_function* tfunc, string self_type = "*@This()");

  string zig_sync_service_handler_interface_call_invocation(t_function* tfunc,
                                                            const string& self_name = "",
                                                            const string& field_prefix = "");

  // Return a string containing all the unpacked service call args given a service call function
  // `t_function`. Only includes the arg names, each of which is prefixed with the optional prefix
  // `field_prefix`, for example: `self.field_0`.
  string zig_sync_service_call_invocation(t_function* tfunc, const string& field_prefix = "");

  // Return a string containing all fields in the struct `tstruct` for use in a function
  // declaration. Each field is followed by its type, for example: `field_0: String`.
  string struct_to_declaration(t_struct* tstruct, t_zig_generator::e_struct_type struct_type);

  // Return a string containing all fields in the struct `tstruct` for use in a function call,
  // for example: `field_0: String`.
  string struct_to_invocation(t_struct* tstruct, const string& field_prefix = "");

  // Write the documentation for a struct, service-call or other documentation-annotated element.
  void render_zigdoc(t_doc* tdoc);

  // Return `true` if the true type of `ttype` is a thrift double, `false` otherwise.

  // Return a string representing the zig type given a `t_type`.
  string to_zig_type(t_type* ttype);

  // Return a string representing the rift `protocol::TType` given a `t_type`.
  string to_zig_field_type_enum(t_type* ttype);

  // Return `true` if we can write a const of the form `pub const FOO: ...`.
  bool can_generate_simple_const(t_type* ttype);

  // Return `true` if we cannot write a standard zig constant (because the type needs some
  // allocation).
  bool can_generate_const_holder(t_type* ttype);

  // Return `true` if this type is a void, and should be represented by the zig `void` type.
  bool is_void(t_type* ttype);

  t_field::e_req actual_field_req(t_field* tfield, t_zig_generator::e_struct_type struct_type);

  // Return `true` if this `t_field::e_req` is either `t_field::T_OPTIONAL` or
  // `t_field::T_OPT_IN_REQ_OUT` and needs to be wrapped by an `Option<TYPE_NAME>`, `false`
  // otherwise.
  bool is_optional_when_reading_from_proto(t_field::e_req req);

  // Return `true` if the service call has arguments, `false` otherwise.
  bool has_args(t_function* tfunc);

  // Return `true` if a service call has non-`()` arguments, `false` otherwise.
  bool has_non_void_args(t_function* tfunc);

  // Return `pub ` (notice trailing whitespace!) if the struct should be public, `` (empty string)
  // otherwise.
  string visibility_qualifier(t_zig_generator::e_struct_type struct_type);

  // Returns the namespace prefix for a given Thrift service. If the type is defined in the
  // presently-computed Thrift program, then an empty string is returned.
  string zig_namespace(t_service* tservice);

  // Returns the namespace prefix for a given Thrift type. If the type is defined in the
  // presently-computed Thrift program, then an empty string is returned.
  string zig_namespace(t_type* ttype);

  // Zig names of the declarations in the file generated for one program. Other files refer to
  // them, so they depend only on that program.
  struct program_names {
    set<string> taken;
    std::map<string, string> types; // by IDL name, because forward references are other objects
    std::map<const t_const*, string> consts;
    std::map<const t_service*, string> services;   // prefix of the service types
    std::map<const t_function*, string> functions; // prefix of the argument and result types
  };
  std::map<const t_program*, program_names> program_names_;

  // Names that are only used inside the file being generated.
  std::map<string, string> module_names_; // by zig_file_name
  std::map<string, string> method_names_;
  set<string> parameter_taken_names_;

  const program_names& names_of(const t_program* program);
  void assign_file_names(const set<const t_program*>& modules);

  // Throws if this program and those that it includes would not all get a file of their own.
  void reject_shared_file_names();
  string zig_module_identifier(const string& file_name);

  // Returns the Zig name of a struct, union, exception, enum or typedef, without namespace.
  string zig_type_name(t_type* ttype);

  // Returns the name under which this file imports another program.
  string zig_module_name(const t_program* program);

  // Returns the Zig name of a member with the given IDL name. Primitive type names stay
  // unchanged because Zig allows them as field names.
  string zig_field_name(t_field* tfield);
  string zig_union_field_name(t_field* tfield);

  // Returns the names of the service method parameters for an argument list, in sorted order.
  vector<string> zig_parameter_names(t_struct* arglist);

  // Converts an enum value name into a variant that does not clash with any Zig reserved
  // keywords or primitive type names.
  string zig_safe_name(const string& name);

  // Return the name of the function that users will invoke to make outgoing service calls.
  string service_call_client_function_name(t_function* tfunc);

  // Return the name of the function that users will have to implement to handle incoming service
  // calls.
  string service_call_handler_function_name(t_function* tfunc);

  string client_call_result_struct_name(t_service* tservice, t_function* tfunc);

  // Return the name of the struct used to pack the arguments for the thrift service call.
  string service_call_args_struct_name(t_service* tservice, t_function* tfunc);

  // Return the name of the struct used to pack the return value
  // and user-defined exceptions for the thrift service call.
  string service_call_result_struct_name(t_service* tservice, t_function* tfunc);

  // Return the struct name for the sync service client given a `t_service`.
  string zig_sync_client_trait_name(t_service* tservice);

  // Return the struct name that users will have to implement for the server half of a Thrift
  // service.
  string zig_sync_handler_interface_name(t_service* tservice);

  // Return the struct name for the  server half of a Thrift service.
  string zig_sync_processor_name(t_service* tservice);

  // Camel-case type/variant names and make them Zig friendly.
  string zig_camel_case(const string& name);

  // Replace all instances of `search_string` with `replace_string` in `target`.
  void string_replace(string& target, const string& search_string, const string& replace_string);

  // Adjust field identifier to correctly handle unspecified field identifiers
  // THRIFT-4953
  string zig_safe_field_id(int32_t id);
};

// Internal names never end with an underscore, so adding one is enough to avoid them.
static bool is_internal_name(const string& name) {
  return name.compare(0, ZIG_INTERNAL_PREFIX.size(), ZIG_INTERNAL_PREFIX) == 0 && name.back() != '_';
}

// Appends underscores until `name` is usable and not taken, and takes it.
static string claim_name(string name, set<string>& taken) {
  while (name == "_" || is_internal_name(name) || taken.count(name)
         || ZIG_RESERVED_WORDS_SET.count(name) || is_zig_primitive_name(name)) {
    name += "_";
  }
  taken.insert(name);
  return name;
}

// Claims a name for each of `names`. Names that are free are claimed first, so that they never
// change because of another name that needs an underscore.
static std::map<string, string> claim_names(const vector<string>& names, set<string>& taken) {
  std::map<string, string> claimed;
  vector<string> clashing;
  for (const string& name : names) {
    if (claimed.count(name)) {
      continue;
    }
    set<string> attempt(taken);
    if (claim_name(name, attempt) == name) {
      taken.insert(name);
      claimed[name] = name;
    } else {
      clashing.push_back(name);
    }
  }
  for (const string& name : clashing) {
    if (!claimed.count(name)) {
      claimed[name] = claim_name(name, taken);
    }
  }
  return claimed;
}

// Appends an underscore to reserved names. A name that already is a reserved name with underscores
// gets one more, so that different names always stay different.
static string escape_member_name(const string& name, bool escape_primitives) {
  const string stem = name.substr(0, name.find_last_not_of('_') + 1);
  // `_` alone is not an identifier in Zig
  if (stem.empty() || is_internal_name(stem)) {
    return name + "_";
  }
  for (const string& candidate : {name, stem}) {
    if (ZIG_RESERVED_WORDS_SET.count(candidate) || ZIG_MEMBER_NAMES_SET.count(candidate)
        || (escape_primitives && is_zig_primitive_name(candidate))) {
      return name + "_";
    }
  }
  return name;
}

// Returns the name of the generated file without its extension. It only depends on the program, so
// that it is the same whether the file is included or not. `namespace *` does not count: it names
// many existing files that have no need for it.
static string zig_file_name(const t_program* program) {
  const auto& namespaces = program->get_all_namespaces();
  const auto zig_namespace = namespaces.find("zig");
  return zig_namespace == namespaces.end() ? program->get_name()
                                           : zig_namespace->second + "." + program->get_name();
}

void t_zig_generator::init_generator() {
  reject_endless_types();
  reject_shared_file_names();

  gen_dir_ = get_out_dir();
  // make output directory for this thrift program
  MKDIR(gen_dir_.c_str());

  // create the file into which we're going to write the generated code
  string f_gen_name = gen_dir_ + "/" + zig_file_name(get_program()) + ".zig";
  f_gen_.open(f_gen_name.c_str());

  // header comment
  f_gen_ << "// " << autogen_summary() << '\n';
  f_gen_ << "// DO NOT EDIT UNLESS YOU ARE SURE THAT YOU KNOW WHAT YOU ARE DOING" << '\n';
  f_gen_ << '\n';

  render_attributes_and_includes();
}

void t_zig_generator::render_attributes_and_includes() {
  f_gen_ << "const std = @import(\"std\");\n";
  f_gen_ << "const thrift = @import(\"thrift\");\n\n";

  // Types, constants and services of an included file can refer to files that only that file
  // includes, so import those too.
  set<const t_program*> referenced_modules;
  collect_includes(get_program(), referenced_modules);

  assign_file_names(referenced_modules);

  // All files are generated into the same directory, whatever namespace they declare: Zig does not
  // allow a module to import files from outside the directory of its root file.
  if (!module_names_.empty()) {
    std::map<string, string> imports; // sorted, to keep the output stable
    for (const t_program* module : referenced_modules) {
      imports[zig_module_name(module)] = zig_file_name(module) + ".zig";
    }
    for (const auto& import : imports) {
      f_gen_ << "pub const " << import.first << " = @import(\"" << import.second << "\");" << '\n';
    }
    f_gen_ << '\n';
  }
}

void t_zig_generator::collect_includes(const t_program* program,
                                       set<const t_program*>& modules) {
  for (const t_program* include : program->get_includes()) {
    if (modules.insert(include).second) {
      collect_includes(include, modules);
    }
  }
}

void t_zig_generator::close_generator() {
  f_gen_.close();
}

//-----------------------------------------------------------------------------
//
// Consts
//
// NOTE: consider using macros to generate constants
//
//-----------------------------------------------------------------------------

// This is worse than it should be because constants
// aren't (sensibly) limited to scalar types
void t_zig_generator::generate_const(t_const* tconst) {
  string name = tconst->get_name();
  t_type* ttype = tconst->get_type();
  t_const_value* tvalue = tconst->get_value();

  render_zigdoc((t_doc*)tconst);
  if (can_generate_simple_const(ttype)) {
    render_const_value(names_of(get_program()).consts.at(tconst), ttype, tvalue);
  } else if (can_generate_const_holder(ttype)) {
    render_const_value_holder(names_of(get_program()).consts.at(tconst), ttype, tvalue);
  } else {
    throw "cannot generate const for " + name;
  }
}

void t_zig_generator::render_const_value(const string& name, t_type* ttype, t_const_value* tvalue) {
  if (!can_generate_simple_const(ttype)) {
    throw "cannot generate simple zig constant for " + ttype->get_name();
  }

  f_gen_ << "pub const " << name << ": " << to_zig_type(ttype) << " = ";
  render_const_value(ttype, tvalue);
  f_gen_ << ";" << '\n';
  f_gen_ << '\n';
}

void t_zig_generator::render_const_value_holder(const string& holder_name,
                                                t_type* ttype,
                                                t_const_value* tvalue) {
  if (!can_generate_const_holder(ttype)) {
    throw "cannot generate constant holder for " + ttype->get_name();
  }

  reset_const_block_labels();

  f_gen_ << indent() << "pub const " << holder_name << " = struct {" << '\n';
  indent_up();

  f_gen_ << indent() << "pub fn const_value(__allocator: std.mem.Allocator) !" << to_zig_type(ttype) << " {"
         << '\n';
  indent_up();
  if (!const_value_uses_allocator(ttype, tvalue)) {
    f_gen_ << indent() << "_ = __allocator;" << '\n';
  }
  f_gen_ << indent() << "return ";
  render_const_value(ttype, tvalue);
  f_gen_ << ";" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  indent_down();
  f_gen_ << indent() << "};" << '\n';
  f_gen_ << '\n';
}

void t_zig_generator::render_const_value(t_type* ttype, t_const_value* tvalue) {
  t_type* true_type = get_true_type(ttype);
  if (true_type->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)true_type;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_STRING:
      if (tbase_type->is_binary()) {
        f_gen_ << "try thrift.BinaryBytes.initFromSlice(__allocator, \"" << get_escaped_string(tvalue)
               << "\")";
      } else {
        f_gen_ << "try thrift.String.initFromSlice(__allocator, \"" << get_escaped_string(tvalue)
               << "\")";
      }
      break;
    case t_base_type::TYPE_UUID:
      f_gen_ << "thrift.UUID.parse(\"" << get_escaped_string(tvalue) << "\") catch unreachable";
      break;
    case t_base_type::TYPE_BOOL:
      f_gen_ << (tvalue->get_integer() ? "true" : "false");
      break;
    case t_base_type::TYPE_I8:
    case t_base_type::TYPE_I16:
    case t_base_type::TYPE_I32:
    case t_base_type::TYPE_I64:
      f_gen_ << tvalue->get_integer();
      break;
    case t_base_type::TYPE_DOUBLE:
      f_gen_ << render_double_literal(tvalue);
      break;
    default:
      throw "cannot generate const value for " + t_base_type::t_base_name(tbase_type->get_base());
    }
  } else if (true_type->is_enum()) {
    f_gen_ << "." << zig_safe_name(tvalue->get_identifier_name());
  } else if (is_union(true_type)) {
    render_const_union(true_type, tvalue);
  } else if (true_type->is_struct() || true_type->is_xception()) {
    render_const_struct(true_type, tvalue);
  } else if (true_type->is_container()) {
    if (true_type->is_list()) {
      render_const_list(true_type, tvalue);
    } else if (true_type->is_set()) {
      render_const_set(true_type, tvalue);
    } else if (true_type->is_map()) {
      render_const_map(true_type, tvalue);
    } else {
      throw "cannot generate const container value for " + true_type->get_name();
    }
  } else {
    throw "cannot generate const value for " + true_type->get_name();
  }
}

string t_zig_generator::render_double_literal(t_const_value* tvalue) {
  const double value = tvalue->get_type() == t_const_value::CV_INTEGER
                           ? static_cast<double>(tvalue->get_integer())
                           : tvalue->get_double();

  // A literal too large for a double is read as infinity, which has no literal in Zig.
  if (std::isinf(value)) {
    return value < 0 ? "-std.math.inf(f64)" : "std.math.inf(f64)";
  }

  // Use the fewest digits that still read back as the same value.
  string literal;
  for (int precision = std::numeric_limits<double>::digits10;
       precision <= std::numeric_limits<double>::max_digits10; ++precision) {
    std::ostringstream out;
    out.imbue(std::locale::classic());
    out << std::setprecision(precision) << value;
    literal = out.str();
    if (std::strtod(literal.c_str(), nullptr) == value) {
      break;
    }
  }

  // Without a fraction or an exponent this would be an integer literal, which cannot express -0.
  if (literal.find_first_not_of("-0123456789") == string::npos) {
    literal += ".0";
  }
  return literal;
}

t_field* t_zig_generator::find_const_struct_field(t_struct* tstruct, t_const_value* key) {
  for (auto field : tstruct->get_members()) {
    if (field->get_name() == key->get_string()) {
      return field;
    }
  }
  throw "type error: " + tstruct->get_name() + " has no field " + key->get_string();
}

bool t_zig_generator::const_value_uses_allocator(t_type* ttype, t_const_value* tvalue) {
  t_type* true_type = get_true_type(ttype);
  if (is_union(true_type)) {
    for (const auto& entry : tvalue->get_map()) {
      t_field* field = find_const_struct_field((t_struct*)true_type, entry.first);
      if (is_boxed(field) || const_value_uses_allocator(field->get_type(), entry.second)) {
        return true;
      }
    }
    return false;
  }
  return true_type->is_struct() || true_type->is_xception() || type_requires_alloc(true_type);
}

void t_zig_generator::render_const_field_value(t_field* field, t_const_value* tvalue) {
  if (is_boxed(field)) {
    f_gen_ << "try " << field_zig_type(field) << ".init(__allocator, ";
  }
  render_const_value(field->get_type(), tvalue);
  if (is_boxed(field)) {
    f_gen_ << ")";
  }
}

void t_zig_generator::render_const_union(t_type* ttype, t_const_value* tvalue) {
  const auto& val = tvalue->get_map();
  if (val.size() > 1) {
    throw "type error: constant of union " + ttype->get_name() + " sets more than one field";
  }

  f_gen_ << to_zig_type(ttype) << "{ ";
  if (val.empty()) {
    f_gen_ << "._unknown = {}";
  } else {
    t_field* field = find_const_struct_field((t_struct*)ttype, val.begin()->first);
    f_gen_ << "." << zig_field_name(field) << " = ";
    render_const_field_value(field, val.begin()->second);
  }
  f_gen_ << " }";
}

string t_zig_generator::render_const_owner(const string& zig_type, const std::function<void()>& render_value) {
  const string var_name(next_const_var_name());
  f_gen_ << indent() << "var " << var_name << ": " << zig_type << " = ";
  render_value();
  f_gen_ << ";" << '\n';
  f_gen_ << indent() << "errdefer " << var_name << ".deinit();" << '\n';
  return var_name;
}

void t_zig_generator::render_const_struct(t_type* ttype, t_const_value* tvalue) {
  t_struct* tstruct = (t_struct*)ttype;
  const string block_label(next_const_block_label());
  f_gen_ << block_label << ": {" << '\n';
  indent_up();

  // Values that own memory are created first, so that they are freed if creating a later one fails.
  vector<std::pair<t_field*, std::function<void()>>> values;
  set<t_field*> rendered;
  for (const auto& entry : tvalue->get_map()) {
    t_field* field = find_const_struct_field(tstruct, entry.first);
    t_const_value* field_value = entry.second;
    rendered.insert(field);
    values.emplace_back(field, [this, field, field_value]() {
      render_const_field_value(field, field_value);
    });
  }
  // init has no default for these fields, so the ones the constant leaves out need a value too
  for (auto field : tstruct->get_members()) {
    if (rendered.count(field) > 0 || field_is_optional_in_init_args(field)) {
      continue;
    }
    values.emplace_back(field, [this, field]() {
      if (field_default_value_needs_try(field, T_REGULAR)) {
        f_gen_ << "try ";
      }
      render_field_default_value_rhs(field, T_REGULAR);
    });
  }

  std::map<t_field*, string> owners;
  for (const auto& value : values) {
    if (field_requires_alloc(value.first)) {
      owners[value.first] = render_const_owner(field_zig_type(value.first), value.second);
    }
  }

  f_gen_ << indent() << "break :" << block_label << " try " << to_zig_type(ttype)
         << ".init(__allocator, .{" << '\n';
  indent_up();
  for (const auto& value : values) {
    f_gen_ << indent() << "." << zig_field_name(value.first) << " = ";
    if (owners.count(value.first) > 0) {
      f_gen_ << owners[value.first];
    } else {
      value.second();
    }
    f_gen_ << "," << '\n';
  }
  indent_down();
  f_gen_ << indent() << "});" << '\n';
  indent_down();
  f_gen_ << indent() << "}";
}

void t_zig_generator::render_const_insert(const string& call,
                                          const vector<std::pair<t_type*, t_const_value*>>& args) {
  // Until the container has taken them, the values that own memory have to be freed on failure.
  bool needs_scope = false;
  for (const auto& arg : args) {
    needs_scope = needs_scope || type_requires_alloc(arg.first);
  }
  if (needs_scope) {
    f_gen_ << indent() << "{" << '\n';
    indent_up();
  }

  vector<string> owners;
  for (const auto& arg : args) {
    owners.push_back(!type_requires_alloc(arg.first) ? "" : render_const_owner(to_zig_type(arg.first), [&]() {
      render_const_value(arg.first, arg.second);
    }));
  }
  f_gen_ << indent() << "try " << call << "(";
  for (size_t i = 0; i < args.size(); ++i) {
    f_gen_ << (i > 0 ? ", " : "") << owners[i];
    if (owners[i].empty()) {
      render_const_value(args[i].first, args[i].second);
    }
  }
  f_gen_ << ");" << '\n';

  if (needs_scope) {
    indent_down();
    f_gen_ << indent() << "}" << '\n';
  }
}

void t_zig_generator::render_const_container_var(t_type* ttype, const string& var_name, bool is_empty) {
  f_gen_ << indent() << (is_empty ? "const " : "var ") << var_name << ": " << to_zig_type(ttype)
         << " = .init(__allocator);" << '\n';
  if (!is_empty) {
    f_gen_ << indent() << "errdefer " << var_name << ".deinit();" << '\n';
  }
}

void t_zig_generator::render_const_list(t_type* ttype, t_const_value* tvalue) {
  t_type* elem_type = ((t_list*)ttype)->get_elem_type();
  string block_label(next_const_block_label());
  string var_name(next_const_var_name());
  f_gen_ << block_label << ": {" << '\n';
  indent_up();
  const vector<t_const_value*>& elems = tvalue->get_list();
  render_const_container_var(ttype, var_name, elems.empty());
  vector<t_const_value*>::const_iterator elem_iter;
  for (elem_iter = elems.begin(); elem_iter != elems.end(); ++elem_iter) {
    t_const_value* elem_value = (*elem_iter);
    render_const_insert(var_name + ".append", {{elem_type, elem_value}});
  }
  f_gen_ << indent() << "break :" << block_label << " " << var_name << ";" << '\n';
  indent_down();
  f_gen_ << indent() << "}";
}

void t_zig_generator::render_const_set(t_type* ttype, t_const_value* tvalue) {
  t_type* elem_type = ((t_set*)ttype)->get_elem_type();
  const vector<t_const_value*>& elems = tvalue->get_list();
  string block_label(next_const_block_label());
  string var_name(next_const_var_name());
  f_gen_ << block_label << ": {" << '\n';
  indent_up();
  render_const_container_var(ttype, var_name, elems.empty());
  vector<t_const_value*>::const_iterator elem_iter;
  for (elem_iter = elems.begin(); elem_iter != elems.end(); ++elem_iter) {
    t_const_value* elem_value = (*elem_iter);
    render_const_insert(var_name + ".put", {{elem_type, elem_value}});
  }
  f_gen_ << indent() << "break :" << block_label << " " << var_name << ";" << '\n';
  indent_down();
  f_gen_ << indent() << "}";
}

void t_zig_generator::render_const_map(t_type* ttype, t_const_value* tvalue) {
  t_type* key_type = ((t_map*)ttype)->get_key_type();
  t_type* val_type = ((t_map*)ttype)->get_val_type();
  const map<t_const_value*, t_const_value*, t_const_value::value_compare>& elems
      = tvalue->get_map();
  string block_label(next_const_block_label());
  string var_name(next_const_var_name());
  f_gen_ << block_label << ": {" << '\n';
  indent_up();
  render_const_container_var(ttype, var_name, elems.empty());
  map<t_const_value*, t_const_value*, t_const_value::value_compare>::const_iterator elem_iter;
  for (elem_iter = elems.begin(); elem_iter != elems.end(); ++elem_iter) {
    t_const_value* key_value = elem_iter->first;
    t_const_value* val_value = elem_iter->second;

    render_const_insert(var_name + ".put", {{key_type, key_value}, {val_type, val_value}});
  }
  f_gen_ << indent() << "break :" << block_label << " " << var_name << ";" << '\n';
  indent_down();
  f_gen_ << indent() << "}";
}

string t_zig_generator::next_const_block_label() {
  return "const_blk_" + std::to_string(const_block_label_id_++);
}

string t_zig_generator::next_const_var_name() {
  return "__const_tmp_" + std::to_string(const_block_label_id_++);
}

void t_zig_generator::reset_const_block_labels() {
  const_block_label_id_ = 0;
}

//-----------------------------------------------------------------------------
//
// Typedefs
//
//-----------------------------------------------------------------------------

void t_zig_generator::generate_typedef(t_typedef* ttypedef) {
  std::string actual_type = to_zig_type(ttypedef->get_type());
  render_zigdoc((t_doc*)ttypedef);
  f_gen_ << "pub const " << zig_type_name(ttypedef) << " = " << actual_type << ";"
         << '\n';
  f_gen_ << '\n';
}

//-----------------------------------------------------------------------------
//
// Enums
//
//-----------------------------------------------------------------------------

void t_zig_generator::generate_enum(t_enum* tenum) {
  string enum_name(zig_type_name(tenum));
  render_zigdoc((t_doc*)tenum);
  f_gen_ << "pub const " << enum_name << " = enum(i32) {\n";

  indent_up();
  vector<t_enum_value*> constants = tenum->get_constants();
  vector<t_enum_value*>::iterator constants_iter;
  for (constants_iter = constants.begin(); constants_iter != constants.end(); ++constants_iter) {
    t_enum_value* val = (*constants_iter);
    if (tenum->get_constant_by_value(val->get_value()) != val) {
      continue; // rendered as an alias below
    }
    render_zigdoc((t_doc*)val);
    f_gen_ << indent() << zig_safe_name(val->get_name()) << " = " << val->get_value() << "," << '\n';
  }
  f_gen_ << indent() << "_," << '\n';

  // Zig does not allow two enum fields with the same value: the first name in the IDL is the field,
  // the others are constants. They can be used in the same way, as in `.NAME`.
  for (t_enum_value* val : constants) {
    const t_enum_value* first = tenum->get_constant_by_value(val->get_value());
    if (first != val) {
      render_zigdoc((t_doc*)val);
      f_gen_ << indent() << "pub const " << zig_safe_name(val->get_name()) << ": @This() = ."
             << zig_safe_name(first->get_name()) << ";" << '\n';
    }
  }

  f_gen_ << indent() << "pub fn writeToProtocol(self: *const @This(), __o_prot: *thrift.TProtocol) !void {"
         << '\n';
  indent_up();
  f_gen_ << indent() << "try __o_prot.writeI32(@intFromEnum(self.*));" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  f_gen_ << indent() << "pub fn readFromProtocol(__allocator: std.mem.Allocator, __i_prot: *thrift.TProtocol) !@This() {"
         << '\n';
  indent_up();
  f_gen_ << indent() << "_ = __allocator;" << '\n';
  f_gen_ << indent() << "return @enumFromInt(try __i_prot.readI32());" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  indent_down();

  f_gen_ << "};\n";
}

//-----------------------------------------------------------------------------
//
// Structs, Unions and Exceptions
//
//-----------------------------------------------------------------------------

bool t_zig_generator::is_boxed(t_field* tfield) {
  return tfield->get_reference() && service_fields_.count(tfield) == 0;
}

string t_zig_generator::field_zig_type(t_field* tfield) {
  const string zig_type = to_zig_type(tfield->get_type());
  return is_boxed(tfield) ? "thrift.Box(" + zig_type + ")" : zig_type;
}

t_field::e_req t_zig_generator::field_req(t_field* tfield) {
  if (is_boxed(tfield) && tfield->get_req() != t_field::T_REQUIRED) {
    return t_field::T_OPTIONAL;
  }
  return tfield->get_req();
}

bool t_zig_generator::field_requires_alloc(t_field* tfield) {
  return is_boxed(tfield) || type_requires_alloc(tfield->get_type());
}

t_struct* t_zig_generator::find_cycle(t_struct* tstruct,
                                      const std::function<bool(t_struct*, t_field*)>& follow,
                                      set<t_struct*>& active,
                                      set<t_struct*>& done) {
  if (done.count(tstruct) > 0) {
    return nullptr;
  }
  if (!active.insert(tstruct).second) {
    return tstruct;
  }
  for (t_field* member : tstruct->get_members()) {
    t_type* ttype = get_true_type(member->get_type());
    if ((ttype->is_struct() || ttype->is_xception()) && follow(tstruct, member)) {
      if (t_struct* found = find_cycle((t_struct*)ttype, follow, active, done)) {
        return found;
      }
    }
  }
  active.erase(tstruct);
  done.insert(tstruct);
  return nullptr;
}

void t_zig_generator::reject_endless_types() {
  set<const t_program*> programs;
  programs.insert(get_program());
  collect_includes(get_program(), programs);

  const auto is_by_value = [this](t_struct*, t_field* member) { return !is_boxed(member); };
  // A union never has to hold a value, not even that of a member with a default value.
  const auto is_always_set = [this](t_struct* parent, t_field* member) {
    return !parent->is_union()
           && (field_req(member) != t_field::T_OPTIONAL || member->get_value() != nullptr);
  };

  set<t_struct*> active, sized, finite;
  for (const t_program* program : programs) {
    for (t_struct* tstruct : program->get_objects()) {
      if (t_struct* found = find_cycle(tstruct, is_by_value, active, sized)) {
        throw "zig: \"" + found->get_name()
            + "\" contains itself by value; mark a field in the cycle as a reference with '&'";
      }
      // Each value would always hold another one, as with `struct A { 1: required A & a }`: the
      // size is fine, but initDefault would never return.
      if (t_struct* found = find_cycle(tstruct, is_always_set, active, finite)) {
        throw "zig: \"" + found->get_name() + "\" always contains another \"" + found->get_name()
            + "\"; make a field in the cycle optional and remove its default value";
      }
    }
  }
}

void t_zig_generator::reject_shared_file_names() {
  set<const t_program*> programs;
  programs.insert(get_program());
  collect_includes(get_program(), programs);

  // A file that is included more than once has several programs, all with the same path.
  std::map<string, set<string>> paths;
  for (const t_program* program : programs) {
    paths[zig_file_name(program)].insert(program->get_path());
  }
  for (const auto& entry : paths) {
    if (entry.second.size() > 1) {
      throw "zig: \"" + *entry.second.begin() + "\" and \"" + *std::next(entry.second.begin())
          + "\" would both be generated as \"" + entry.first
          + ".zig\"; add a different `namespace zig` to one of them";
    }
  }
}

void t_zig_generator::generate_xception(t_struct* txception) {
  render_struct(zig_type_name(txception), txception, t_zig_generator::T_EXCEPTION);
}

void t_zig_generator::generate_struct(t_struct* tstruct) {
  if (tstruct->is_union()) {
    render_union(tstruct);
  } else if (tstruct->is_struct()) {
    render_struct(zig_type_name(tstruct), tstruct, t_zig_generator::T_REGULAR);
  } else {
    throw "cannot generate struct for exception";
  }
}

void t_zig_generator::render_struct(const string& struct_name,
                                    t_struct* tstruct,
                                    t_zig_generator::e_struct_type struct_type) {
  render_type_comment(struct_name);
  render_struct_impl(struct_name, tstruct, struct_type);
}

bool t_zig_generator::type_requires_alloc(t_type* ttype) {
  if (ttype->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)ttype;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_VOID:
      return false;
    case t_base_type::TYPE_STRING:
      return true;
    case t_base_type::TYPE_UUID:
      return false;
    case t_base_type::TYPE_BOOL:
      return false;
    case t_base_type::TYPE_I8:
      return false;
    case t_base_type::TYPE_I16:
      return false;
    case t_base_type::TYPE_I32:
      return false;
    case t_base_type::TYPE_I64:
      return false;
    case t_base_type::TYPE_DOUBLE:
      return false;
    default:
      throw "compiler error: unhandled type";
    }
  } else if (ttype->is_typedef()) {
    t_typedef* ttypedef = (t_typedef*)ttype;
    return type_requires_alloc(ttypedef->get_type());
  } else if (ttype->is_struct()) {
    return struct_requires_alloc((t_struct*)ttype);
  } else if (ttype->is_enum()) {
    return false;
  } else if (ttype->is_xception()) {
    return struct_requires_alloc((t_struct*)ttype);
  } else if (ttype->is_map()) {
    return true;
  } else if (ttype->is_set()) {
    return true;
  } else if (ttype->is_list()) {
    return true;
  }
  return false;
}

bool t_zig_generator::struct_requires_alloc(t_struct* tstruct) {
  // This ends because reject_endless_types has ruled out cycles without a reference.
  for (t_field* member : tstruct->get_members()) {
    if (field_requires_alloc(member)) {
      return true;
    }
  }
  return false;
}

void t_zig_generator::render_struct_impl(const string& struct_name,
                                         t_struct* tstruct,
                                         t_zig_generator::e_struct_type struct_type) {
  render_zigdoc((t_doc*)tstruct);
  f_gen_ << "pub const " << struct_name << " = struct {" << '\n';
  indent_up();

  const vector<t_field*> members = tstruct->get_sorted_members();
  vector<t_field*>::const_iterator members_iter;
  bool hasMembers = !members.empty();

  // isset struct
  if (hasMembers) {
    f_gen_ << indent() << "const __IsSet = struct {" << '\n';
    indent_up();

    for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
      t_field* member = (*members_iter);
      f_gen_ << indent() << zig_field_name(member) << ": bool = false," << '\n';
    }

    indent_down();
    f_gen_ << indent() << "};" << '\n';

    if (struct_type == T_REGULAR || struct_type == T_EXCEPTION) {
      render_struct_init_args(tstruct, struct_type);
    }

    f_gen_ << indent() << "__isset: __IsSet = .{}," << '\n' << '\n';
  } else if (struct_type == T_REGULAR || struct_type == T_EXCEPTION) {
    render_struct_init_args(tstruct, struct_type);
  }

  if (struct_requires_alloc(tstruct) && struct_type != T_ARGS) {
    f_gen_ << indent() << "allocator: std.mem.Allocator," << '\n';
  }

  // render the members
  if (hasMembers) {
    for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
      t_field* member = (*members_iter);
      t_field::e_req member_req = actual_field_req(member, struct_type);

      string zig_type = field_zig_type(member);
      zig_type = member_req == t_field::T_OPTIONAL ? "?" + zig_type : zig_type;

      render_zigdoc((t_doc*)member);
      f_gen_ << indent() << zig_field_name(member) << ": " << zig_type << "," << '\n';
    }
  }

  render_struct_lifecycle_functions(struct_name, tstruct, struct_type);

  render_struct_sync_read(struct_name, tstruct, struct_type);
  render_struct_sync_write(tstruct, struct_type);

  indent_down();
  f_gen_ << "};" << '\n';
  f_gen_ << '\n';
}


void t_zig_generator::render_struct_default_values(t_struct* tstruct,
                                                   t_zig_generator::e_struct_type struct_type) {
  const vector<t_field*>& members = tstruct->get_sorted_members();
  vector<t_field*>::const_iterator members_iter;
  if (struct_type != T_ARGS && struct_requires_alloc(tstruct)) {
    f_gen_ << indent() << ".allocator = __allocator," << '\n';
  }
  for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
    t_field* member = (*members_iter);
    string member_name(zig_field_name(member));

    f_gen_ << indent() << "." << member_name << " = ";
    render_field_default_value_rhs(member, struct_type);
    f_gen_ << ",\n";
  }
}

void t_zig_generator::render_struct_default_assignments(t_struct* tstruct,
                                                        t_zig_generator::e_struct_type struct_type,
                                                        const string& var_name) {
  const vector<t_field*>& members = tstruct->get_sorted_members();
  vector<t_field*>::const_iterator members_iter;
  if (struct_type != T_ARGS && struct_requires_alloc(tstruct)) {
    f_gen_ << indent() << var_name << ".allocator = __allocator;" << '\n';
  }
  for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
    t_field* member = (*members_iter);
    string member_name(zig_field_name(member));

    f_gen_ << indent() << var_name << "." << member_name << " = ";
    if (field_default_value_needs_try(member, struct_type)) {
      f_gen_ << "try ";
    }
    render_field_default_value_rhs(member, struct_type);
    f_gen_ << ";" << '\n';
    t_type* true_type = get_true_type(member->get_type());
    if (field_default_value_needs_try(member, struct_type)
        || (member->get_value() != nullptr && (true_type->is_struct() || true_type->is_xception() || true_type->is_container()))) {
      f_gen_ << indent() << "errdefer ";
      render_struct_member_deallocation(member, var_name);
      if (field_req(member) == t_field::T_OPTIONAL) {
        f_gen_ << ";";
      }
      f_gen_ << '\n';
    }
  }
}

bool t_zig_generator::field_is_optional_in_init_args(t_field* field) {
  return field_req(field) == t_field::T_OPTIONAL || field->get_value() != nullptr;
}

bool t_zig_generator::struct_init_default_uses_allocator(t_struct* tstruct,
                                                         e_struct_type struct_type) {
  if (struct_type != T_ARGS && struct_requires_alloc(tstruct)) {
    return true;
  }

  const vector<t_field*>& members = tstruct->get_sorted_members();
  for (auto member : members) {
    t_type* member_type = get_true_type(member->get_type());
    if (member->get_value() != nullptr && is_union(member_type)) {
      if (const_value_uses_allocator(member_type, member->get_value())) {
        return true;
      }
      continue;
    }
    if ((member_type->is_struct() || member_type->is_xception())
        && (field_req(member) != t_field::T_OPTIONAL || member->get_value() != nullptr)) {
      return true;
    }
    if (field_requires_alloc(member)) {
      return true;
    }
    if (member->get_value() != nullptr) {
      t_type* true_type = get_true_type(member->get_type());
      if (true_type->is_base_type()) {
        t_base_type* tbase_type = (t_base_type*)true_type;
        if (tbase_type->get_base() == t_base_type::TYPE_STRING) {
          return true;
        }
      } else if (true_type->is_container() || true_type->is_struct() || true_type->is_xception()) {
        return true;
      }
    }
  }

  return false;
}

bool t_zig_generator::field_default_value_needs_try(t_field* field, e_struct_type struct_type) {
  (void)struct_type;
  t_type* true_type = get_true_type(field->get_type());

  if (is_boxed(field)) {
    return field->get_value() != nullptr || field_req(field) != t_field::T_OPTIONAL;
  }

  if (field->get_value() != nullptr) {
    if (true_type->is_base_type()) {
      t_base_type* tbase_type = (t_base_type*)true_type;
      return tbase_type->get_base() == t_base_type::TYPE_STRING;
    }
    return false; // rendered as a union literal or a block that returns the errors itself
  }

  if (field_req(field) == t_field::T_OPTIONAL) {
    return false;
  }

  if (true_type->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)true_type;
    return tbase_type->get_base() == t_base_type::TYPE_STRING;
  }
  if (true_type->is_struct() || true_type->is_xception()) {
    return true;
  }

  return false;
}

void t_zig_generator::render_field_default_value_rhs(t_field* field, e_struct_type /*struct_type*/) {
  t_type* ttype = field->get_type();
  t_const_value* tvalue = field->get_value();

  if (tvalue != nullptr) {
    t_type* true_type = get_true_type(ttype);
    if (is_boxed(field)) {
      f_gen_ << field_zig_type(field) << ".init(__allocator, ";
      render_const_value(ttype, tvalue);
      f_gen_ << ")";
      return;
    }
    if (true_type->is_base_type()) {
      t_base_type* tbase_type = (t_base_type*)true_type;
      switch (tbase_type->get_base()) {
      case t_base_type::TYPE_STRING:
        if (tbase_type->is_binary()) {
          f_gen_ << "thrift.BinaryBytes.initFromSlice(__allocator, \"" << get_escaped_string(tvalue)
                 << "\")";
        } else {
          f_gen_ << "thrift.String.initFromSlice(__allocator, \"" << get_escaped_string(tvalue)
                 << "\")";
        }
        return;
      case t_base_type::TYPE_UUID:
        f_gen_ << "comptime thrift.UUID.parse(&\"" << get_escaped_string(tvalue)
               << "\".*) catch unreachable";
        return;
      case t_base_type::TYPE_BOOL:
        f_gen_ << (tvalue->get_integer() ? "true" : "false");
        return;
      case t_base_type::TYPE_I8:
      case t_base_type::TYPE_I16:
      case t_base_type::TYPE_I32:
      case t_base_type::TYPE_I64:
        f_gen_ << tvalue->get_integer();
        return;
      case t_base_type::TYPE_DOUBLE:
        f_gen_ << render_double_literal(tvalue);
        return;
      default:
        throw "cannot generate field default value for " + t_base_type::t_base_name(tbase_type->get_base());
      }
    } else if (true_type->is_enum()) {
      render_const_value(true_type, tvalue);
      return;
    } else if (true_type->is_container()) {
      if (true_type->is_list()) {
        render_const_list(true_type, tvalue);
      } else if (true_type->is_set()) {
        render_const_set(true_type, tvalue);
      } else if (true_type->is_map()) {
        render_const_map(true_type, tvalue);
      } else {
        throw "cannot generate field default container value";
      }
      return;
    } else if (is_union(true_type)) {
      render_const_union(true_type, tvalue);
      return;
    }
    render_const_struct(true_type, tvalue);
    return;
  }

  if (field_req(field) == t_field::T_OPTIONAL) {
    f_gen_ << "null";
    return;
  }

  if (is_boxed(field)) {
    t_type* true_type = get_true_type(ttype);
    const bool needs_try
        = true_type->is_string() || true_type->is_struct() || true_type->is_xception();
    f_gen_ << field_zig_type(field) << ".init(__allocator, " << (needs_try ? "try " : "");
    render_variable_default_value(ttype);
    f_gen_ << ")";
    return;
  }

  render_variable_default_value(ttype);
}

void t_zig_generator::render_struct_init_args(t_struct* tstruct, e_struct_type /*struct_type*/) {
  const vector<t_field*>& members = tstruct->get_sorted_members();

  f_gen_ << indent() << "const __InitArgs = struct {" << '\n';
  indent_up();

  for (auto member : members) {
    string member_name(zig_field_name(member));
    string zig_type = field_zig_type(member);

    if (field_is_optional_in_init_args(member)) {
      f_gen_ << indent() << member_name << ": ?" << zig_type << " = null," << '\n';
    } else {
      f_gen_ << indent() << member_name << ": " << zig_type << "," << '\n';
    }
  }

  indent_down();
  f_gen_ << indent() << "};" << '\n' << '\n';
}

void t_zig_generator::render_init_field_replace_deallocation(t_field* member) {
  if (!field_requires_alloc(member)) {
    return;
  }

  string member_name(zig_field_name(member));
  const string local_name("__field_value");
  if (field_req(member) == t_field::T_OPTIONAL) {
    f_gen_ << indent() << "if (__ret." << member_name << ") |*" << local_name << "| {" << '\n';
    indent_up();
    f_gen_ << indent() << local_name << ".deinit();" << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
  } else {
    f_gen_ << indent() << "__ret." << member_name << ".deinit();" << '\n';
  }
}

void t_zig_generator::render_struct_init_fn(t_struct* tstruct, e_struct_type /*struct_type*/) {
  const vector<t_field*>& members = tstruct->get_sorted_members();

  f_gen_ << indent() << "pub fn init(__allocator: std.mem.Allocator, __args: __InitArgs) !@This() {" << '\n';
  indent_up();

  if (members.empty()) {
    f_gen_ << indent() << "_ = __args;" << '\n';
    f_gen_ << indent() << "return try initDefault(__allocator);" << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
    return;
  }

  f_gen_ << indent() << "var __ret = try initDefault(__allocator);" << '\n';

  for (auto member : members) {
    string member_name(zig_field_name(member));

    if (field_is_optional_in_init_args(member)) {
      f_gen_ << indent() << "if (__args." << member_name << ") |__v| {" << '\n';
      indent_up();
      render_init_field_replace_deallocation(member);
      f_gen_ << indent() << "__ret." << member_name << " = __v;" << '\n';
      indent_down();
      f_gen_ << indent() << "}" << '\n';
    } else {
      render_init_field_replace_deallocation(member);
      f_gen_ << indent() << "__ret." << member_name << " = __args." << member_name << ";" << '\n';
    }
  }

  if (!members.empty()) {
    f_gen_ << indent() << "__ret.__isset = .{" << '\n';
    indent_up();
    for (auto member : members) {
      string member_name(zig_field_name(member));
      if (field_is_optional_in_init_args(member) && member->get_value() == nullptr) {
        f_gen_ << indent() << "." << member_name << " = __args." << member_name << " != null,"
               << '\n';
      } else {
        f_gen_ << indent() << "." << member_name << " = true," << '\n';
      }
    }
    indent_down();
    f_gen_ << indent() << "};" << '\n';
  }

  f_gen_ << indent() << "return __ret;" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

void t_zig_generator::render_struct_lifecycle_functions(
    const string& struct_name,
    t_struct* tstruct,
    t_zig_generator::e_struct_type struct_type) {
  (void)struct_name;
  const vector<t_field*>& members = tstruct->get_sorted_members();
  vector<t_field*>::const_iterator members_iter;

  bool alloc_required = struct_requires_alloc(tstruct);

  // Init with default values (private — used by readFromProtocol and init)
  f_gen_ << indent() << "pub fn initDefault(__allocator: std.mem.Allocator) !@This() {" << '\n';
  indent_up();
  if (members.empty() && !alloc_required) {
    f_gen_ << indent() << "_ = __allocator;" << '\n';
    f_gen_ << indent() << "return .{};" << '\n';
  } else {
    f_gen_ << indent() << "var __ret: @This() = undefined;" << '\n';
    if (!members.empty()) {
      f_gen_ << indent() << "__ret.__isset = .{};" << '\n';
    }
    if (!struct_init_default_uses_allocator(tstruct, struct_type)) {
      f_gen_ << indent() << "_ = __allocator;" << '\n';
    }
    render_struct_default_assignments(tstruct, struct_type, "__ret");
    f_gen_ << indent() << "return __ret;" << '\n';
  }
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  if (struct_type == T_REGULAR || struct_type == T_EXCEPTION) {
    render_struct_init_fn(tstruct, struct_type);
  }

  // Deinit
  bool discard_self = true;
  f_gen_ << indent() << "pub fn deinit(self: *@This()) void {" << '\n';
  indent_up();
  if (!members.empty()) {
    for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
      t_field* member = (*members_iter);
      string member_name(zig_field_name(member));

      if (!field_requires_alloc(member)) {
        continue;
      }
      discard_self = false;

      f_gen_ << indent();
      render_struct_member_deallocation(member);
      f_gen_ << '\n';
    }
  }
  if (discard_self) {
    f_gen_ << indent() << "_ = self;" << '\n';
  }

  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // hash
  f_gen_ << indent() << "pub fn hash(self: *const @This(), __hasher: anytype) void {" << '\n';
  indent_up();
  if (members.empty()) {
    f_gen_ << indent() << "_ = self;" << '\n';
    f_gen_ << indent() << "_ = __hasher;" << '\n';
  } else {
    for (auto member: members) {
      auto member_name = zig_field_name(member);
      f_gen_ << indent() << "thrift.internal.hash(__hasher, self." << member_name << ");" << '\n';
    }
  }
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // eql
  f_gen_ << indent() << "pub fn eql(self: *const @This(), __other: @This()) bool {" << '\n';
  indent_up();
  if (members.empty()) {
    f_gen_ << indent() << "_ = self;" << '\n';
    f_gen_ << indent() << "_ = __other;" << '\n';
  } else {
    for (auto member: members) {
      string self_prefix("self.");
      string other_prefix("__other.");

      auto member_name = zig_field_name(member);
      const string local_name("__field_value");
      string compare_name = member_name;

      if (field_req(member) == t_field::T_OPTIONAL) {
        f_gen_ << indent() << "if (self." << member_name << ") |" << local_name << "| {" << '\n';
        indent_up();
        f_gen_ << indent() << "if (__other." << member_name << " == null) { return false; }" << '\n';
        f_gen_ << indent() << "const __other" << local_name << " = __other." << member_name << ".?;" << '\n';
        self_prefix = "";
        other_prefix = "__other";
        compare_name = local_name;
      }

      f_gen_ << indent() << "if (!(";
      if (is_boxed(member)) {
        f_gen_ << self_prefix << compare_name << ".eql(" << other_prefix << compare_name << ")";
      } else {
        render_struct_member_equality_comparison(member->get_type(), compare_name, self_prefix, other_prefix);
      }
      f_gen_ << ")) {" << '\n';
      indent_up();
      f_gen_ << indent() << "return false;" << '\n';
      indent_down();
      f_gen_ << indent() << "}" << '\n';
      if (field_req(member) == t_field::T_OPTIONAL) {
        indent_down();
        f_gen_ << indent() << "} else if (__other." << member_name << " != null) {" << '\n';
        indent_up();
        f_gen_ << indent() << "return false;" << '\n';
        indent_down();
        f_gen_ << indent() << "}" << '\n';
      }
    }
  }
  f_gen_ << indent() << "return true;" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  f_gen_ << indent() << "pub fn format(self: *const @This(), __writer: *std.Io.Writer) !void {" << '\n';
  indent_up();
  if (members.empty()) {
    f_gen_ << indent() << "_ = self;" << '\n';
    f_gen_ << indent() << "try __writer.writeAll(\"{ }\");" << '\n';
  } else {
    f_gen_ << indent() << "try __writer.writeAll(\"{ \");" << '\n';

    for (auto member: members) {
      f_gen_ << indent() << "try __writer.writeAll(\"" << zig_field_name(member) << " = \");" << '\n';
      f_gen_ << indent() << "try thrift.internal.format(__writer, self." << zig_field_name(member) << ");" << '\n';
      f_gen_ << indent() << "try __writer.writeAll(\", \");" << '\n';
    }

    f_gen_ << indent() << "try __writer.writeAll(\"}\");" << '\n';
  }
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // clone
  bool discard_alloc = true;
  f_gen_ << indent() << "pub fn clone(self: *const @This(), __allocator: std.mem.Allocator) !@This() {" << '\n';
  indent_up();
  if (members.empty()) {
    f_gen_ << indent() << "_ = self;" << '\n';
    f_gen_ << indent() << "_ = __allocator;" << '\n';
    f_gen_ << indent() << "return .{};" << '\n';
  } else {
    f_gen_ << indent() << "var __ret: @This() = undefined;" << '\n';
    f_gen_ << indent() << "__ret.__isset = self.__isset;" << '\n';
    if (alloc_required && struct_type != T_ARGS) {
      f_gen_ << indent() << "__ret.allocator = __allocator;" << '\n';
    }
    for (auto member: members) {
      const string member_name = zig_field_name(member);
      const bool is_optional = field_req(member) == t_field::T_OPTIONAL;

      f_gen_ << indent() << "__ret." << member_name << " = ";
      if (is_optional) {
        f_gen_ << "if (self." << member_name << ") |__field_value| ";
      }
      if (is_boxed(member)) {
        f_gen_ << "try " << (is_optional ? "__field_value" : "self." + member_name)
               << ".clone(__allocator)";
        discard_alloc = false;
      } else if (render_struct_member_clone_invocation(member->get_type(),
                                                is_optional ? "__field_value" : member_name,
                                                is_optional ? "" : "self.")) {
        discard_alloc = false;
      }
      f_gen_ << (is_optional ? " else null;" : ";") << '\n';

      if (field_requires_alloc(member)) {
        f_gen_ << indent() << "errdefer ";
        render_struct_member_deallocation(member, "__ret");
        f_gen_ << (is_optional ? ";" : "") << '\n';
      }
    }

    if (discard_alloc) {
      f_gen_ << indent() << "_ = __allocator;" << '\n';
    }

    f_gen_ << indent() << "return __ret;" << '\n';
  }

  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

void t_zig_generator::render_union(t_struct* tstruct) {
  string union_name(zig_type_name(tstruct));
  render_type_comment(union_name);
  render_union_definition(union_name, tstruct);
}

void t_zig_generator::render_union_definition(const string& union_name, t_struct* tstruct) {
  const vector<t_field*>& members = tstruct->get_sorted_members();
  render_zigdoc((t_doc*)tstruct);
  f_gen_ << "pub const " << union_name << " = union(enum) {" << '\n';
  indent_up();

  vector<t_field*>::const_iterator member_iter;
  for (member_iter = members.begin(); member_iter != members.end(); ++member_iter) {
    t_field* tfield = (*member_iter);
    render_zigdoc((t_doc*)tfield);
    f_gen_ << indent() << zig_union_field_name(tfield) << ": " << field_zig_type(tfield)
           << "," << '\n';
  }
  f_gen_ << indent() << "_unknown: void," << '\n';

  f_gen_ << indent() << "pub fn hash(self: *const @This(), __hasher: anytype) void {" << '\n';
  indent_up();
  f_gen_ << indent() << "thrift.internal.unionHash(__hasher, self.*);" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  f_gen_ << indent() << "pub fn eql(self: *const @This(), __other: @This()) bool {" << '\n';
  indent_up();
  f_gen_ << indent() << "return thrift.internal.unionEql(self.*, __other);" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  f_gen_ << indent() << "pub fn format(self: *const @This(), __writer: *std.Io.Writer) !void {" << '\n';
  indent_up();
  f_gen_ << indent() << "try thrift.internal.unionFormat(__writer, self.*);" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  render_union_lifecycle_functions(tstruct);
  render_union_sync_read(union_name, tstruct);
  render_union_sync_write(union_name, tstruct);

  indent_down();
  f_gen_ << "};" << '\n';
  f_gen_ << '\n';
}

void t_zig_generator::render_union_lifecycle_functions(t_struct* tstruct) {
  const vector<t_field*>& members = tstruct->get_sorted_members();

  f_gen_ << indent() << "pub fn initDefault(_: std.mem.Allocator) !@This() {" << '\n';
  indent_up();
  f_gen_ << indent() << "return .{ ._unknown = {} };" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  f_gen_ << indent() << "pub fn deinit(self: *@This()) void {" << '\n';
  indent_up();
  f_gen_ << indent() << "switch (self.*) {" << '\n';
  indent_up();
  for (auto member : members) {
    string arm_name = zig_union_field_name(member);
    f_gen_ << indent() << "." << arm_name << " => ";
    if (field_requires_alloc(member)) {
      f_gen_ << "|*__payload| __payload.deinit()," << '\n';
    } else {
      f_gen_ << "{}," << '\n';
    }
  }
  f_gen_ << indent() << "._unknown => {}," << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  bool uses_allocator = false;
  f_gen_ << indent() << "pub fn clone(self: *const @This(), __allocator: std.mem.Allocator) !@This() {"
         << '\n';
  indent_up();
  f_gen_ << indent() << "const __dup: @This() = switch (self.*) {" << '\n';
  indent_up();
  for (auto member : members) {
    string arm_name = zig_union_field_name(member);
    f_gen_ << indent() << "." << arm_name << " => |__payload| .{ ." << arm_name << " = ";
    if (field_requires_alloc(member)) {
      f_gen_ << "try __payload.clone(__allocator)";
      uses_allocator = true;
    } else {
      f_gen_ << "__payload";
    }
    f_gen_ << " }," << '\n';
  }
  f_gen_ << indent() << "._unknown => .{ ._unknown = {} }," << '\n';
  indent_down();
  f_gen_ << indent() << "};" << '\n';
  if (!uses_allocator) {
    f_gen_ << indent() << "_ = __allocator;" << '\n';
  }
  f_gen_ << indent() << "return __dup;" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

//-----------------------------------------------------------------------------
//
// Sync Struct Write
//
//-----------------------------------------------------------------------------

void t_zig_generator::render_struct_sync_write(t_struct* tstruct,
                                               t_zig_generator::e_struct_type struct_type) {
  f_gen_ << indent()
         << "pub fn writeToProtocol(self: *const @This(), __o_prot: *thrift.TProtocol) !void {" << '\n';
  indent_up();
  vector<t_field*> members = tstruct->get_sorted_members();

  if (members.empty()) {
    f_gen_ << indent() << "_ = self;" << '\n';
  }

  // write struct header to output protocol
  // note: use the *original* struct name here
  // f_gen_ << indent()
  //        << "let struct_ident = TStructIdentifier::new(\"" + tstruct->get_name() + "\");" <<
  //        '\n';
  f_gen_ << indent() << "try __o_prot.writeStructBegin(";
  struct_identifier_creation("undefined", tstruct->get_name());
  f_gen_ << ");" << '\n';

  // write struct members to output protocol
  if (!members.empty()) {
    vector<t_field*>::iterator members_iter;
    for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
      t_field* member = (*members_iter);
      t_field::e_req member_req = actual_field_req(member, struct_type);
      string member_var("self." + zig_field_name(member));
      f_gen_ << indent() << "{" << '\n';
      indent_up();
      render_struct_field_sync_write(member_var, false, member, member_req);
      indent_down();
      f_gen_ << indent() << "}" << '\n';
    }
  }

  // write struct footer to output protocol
  f_gen_ << indent() << "try __o_prot.writeFieldStop();" << '\n';
  f_gen_ << indent() << "try __o_prot.writeStructEnd();" << '\n';

  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

void t_zig_generator::render_union_sync_write(const string& /*union_name*/, t_struct* tstruct) {
  f_gen_ << indent()
         << "pub fn writeToProtocol(self: *const @This(), __o_prot: *thrift.TProtocol) !void {" << '\n';
  indent_up();

  vector<t_field*> members = tstruct->get_sorted_members();
  if (members.empty()) {
    f_gen_ << indent() << "_ = self;" << '\n';
  }

  // write struct header to output protocol
  // note: use the *original* struct name here
  f_gen_ << indent() << "try __o_prot.writeStructBegin(";
  struct_identifier_creation("undefined", tstruct->get_name());
  f_gen_ << ");" << '\n';

  // write the enum field to the output protocol
  if (!members.empty()) {
    f_gen_ << indent() << "switch(self.*) {" << '\n';
    indent_up();
    vector<t_field*>::iterator members_iter;
    for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
      t_field* member = (*members_iter);
      t_field::e_req member_req = t_field::T_REQUIRED;
      t_type* ttype = member->get_type();
      if (ttype->is_typedef()) {
        // get the actual type of typedef
        ttype = ((t_typedef*)ttype)->get_type();
      }
      f_gen_ << indent() << "." << zig_union_field_name(member) << " => |__f| {" << '\n';
      indent_up();
      render_struct_field_sync_write("__f", true, member, member_req);
      indent_down();
      f_gen_ << indent() << "}," << '\n';
    }
    f_gen_ << indent() << "._unknown => {}," << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
  }

  // write struct footer to output protocol
  f_gen_ << indent() << "try __o_prot.writeFieldStop();" << '\n';
  f_gen_ << indent() << "try __o_prot.writeStructEnd();" << '\n';

  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

void t_zig_generator::render_struct_field_sync_write(const string& field_var,
                                                     bool field_var_is_ref,
                                                     t_field* tfield,
                                                     t_field::e_req req) {
  t_type* field_type = tfield->get_type();
  // t_type* actual_type = get_true_type(field_type);

  ostringstream field_stream;
  field_stream << "thrift.protocol.TFieldIdentifier.init("
               << "\"" << tfield->get_name() << "\""
               << ", " // note: use *original* name
               << to_zig_field_type_enum(field_type) << ", " << tfield->get_key() << ")";
  string field_ident_string = field_stream.str();

  if (req == t_field::T_OPTIONAL) {
    string let_var = "__fld_var";

    f_gen_ << indent() << "if (" << field_var << ") |" << let_var << "| {" << '\n';
    indent_up();
    f_gen_ << indent() << "try __o_prot.writeFieldBegin(";
    field_identifier_creation("undefined", tfield->get_name(), to_zig_field_type_enum(field_type),
                              std::to_string(tfield->get_key()));
    f_gen_ << ");" << '\n';
    render_field_value_sync_write("__fld_var", true, tfield);
    f_gen_ << indent() << "try __o_prot.writeFieldEnd();" << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
  } else {
    f_gen_ << indent() << "try __o_prot.writeFieldBegin(";
    field_identifier_creation("undefined", tfield->get_name(), to_zig_field_type_enum(field_type),
                              std::to_string(tfield->get_key()));
    f_gen_ << ");" << '\n';
    render_field_value_sync_write(field_var, field_var_is_ref, tfield);
    f_gen_ << indent() << "try __o_prot.writeFieldEnd();" << '\n';
  }
}

void t_zig_generator::render_field_value_sync_write(const string& field_var,
                                                    bool field_var_is_ref,
                                                    t_field* tfield) {
  if (is_boxed(tfield)) {
    f_gen_ << indent() << "try " << field_var << ".writeToProtocol(__o_prot);" << '\n';
  } else {
    render_type_sync_write(field_var, field_var_is_ref, tfield->get_type());
  }
}

void t_zig_generator::render_type_sync_write(const string& type_var,
                                             bool type_var_is_ref,
                                             t_type* ttype) {
  if (ttype->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)ttype;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_VOID:
      throw "cannot write field of type TYPE_VOID to output protocol";
    case t_base_type::TYPE_STRING: {
      if (tbase_type->is_binary()) {
        f_gen_ << indent() << "try __o_prot.writeBytes(" + type_var + ");" << '\n';
      } else {
        f_gen_ << indent() << "try __o_prot.writeString(" + type_var + ");" << '\n';
      }
      return;
    }
    case t_base_type::TYPE_UUID:
      f_gen_ << indent() << "try __o_prot.writeUUID(" + type_var + ");" << '\n';
      return;
    case t_base_type::TYPE_BOOL:
      f_gen_ << indent() << "try __o_prot.writeBool(" + type_var + ");" << '\n';
      return;
    case t_base_type::TYPE_I8:
      f_gen_ << indent() << "try __o_prot.writeI8(" + type_var + ");" << '\n';
      return;
    case t_base_type::TYPE_I16:
      f_gen_ << indent() << "try __o_prot.writeI16(" + type_var + ");" << '\n';
      return;
    case t_base_type::TYPE_I32:
      f_gen_ << indent() << "try __o_prot.writeI32(" + type_var + ");" << '\n';
      return;
    case t_base_type::TYPE_I64:
      f_gen_ << indent() << "try __o_prot.writeI64(" + type_var + ");" << '\n';
      return;
    case t_base_type::TYPE_DOUBLE:
      f_gen_ << indent() << "try __o_prot.writeDouble(" + type_var + ");" << '\n';
      return;
    default:
      throw "compiler error: unhandled type";
    }
  } else if (ttype->is_typedef()) {
    t_typedef* ttypedef = (t_typedef*)ttype;
    render_type_sync_write(type_var, type_var_is_ref, ttypedef->get_type());
    return;
  } else if (ttype->is_enum() || ttype->is_struct() || ttype->is_xception() ||
      ttype->is_map() || ttype->is_list() || ttype->is_set()) {
    f_gen_ << indent() << "try " << type_var + ".writeToProtocol(__o_prot);" << '\n';
    return;
  }

  throw "cannot write unsupported type " + ttype->get_name();
}

bool t_zig_generator::needs_deref_on_container_write(t_type* ttype) {
  ttype = get_true_type(ttype);
  return ttype->is_base_type() && !ttype->is_string();
}

//-----------------------------------------------------------------------------
//
// Sync Struct Read
//
//-----------------------------------------------------------------------------

void t_zig_generator::render_struct_sync_read(const string& struct_name,
                                              t_struct* tstruct,
                                              t_zig_generator::e_struct_type struct_type) {
  f_gen_ << indent() << "pub fn readFromProtocol(__allocator: std.mem.Allocator, __i_prot: *thrift.TProtocol) !"
         << struct_name << " {" << '\n';

  indent_up();

  f_gen_ << indent() << "var __structIdent = try __i_prot.readStructBegin(__allocator);" << '\n';
  f_gen_ << indent() << "defer __structIdent.deinit();" << '\n';

  const vector<t_field*> members = tstruct->get_sorted_members();

  // FIXME: this will cause some possible allocations to occur, when values with declared defaults
  // are missing in the wire, this function later backfills those values from the defaults declared
  // in the IDL, which means the values initialized by initDefault get deinited. Maybe it's worth
  // exploring deleting this initDefault call and just make sure all these values are properly set
  // to avoid unnecessary allocations
  f_gen_ << indent() << "var __temp_struct: " << struct_name << " = try .initDefault(__allocator);\n";
  f_gen_ << indent() << "errdefer __temp_struct.deinit();\n\n";

  // FIXME: when a field is already set, consider skipping the wire payload
  // with i_prot.skip instead of deinit+re-read. Although not likely, if the
  // allocator passed in is backed by an ArenaAllocator with a noop on deinit
  // (like Zig's std one), there's a risk of too many duplicates blowing the
  // heap up.

  // now loop through the fields we've received
  f_gen_ << indent() << "while (true) {" << '\n'; // start loop
  indent_up();

  // break out if you've found the Stop field
  f_gen_ << indent() << "var __field_ident = try __i_prot.readFieldBegin(__allocator);" << '\n';
  f_gen_ << indent() << "defer __field_ident.deinit();" << '\n';
  f_gen_ << indent() << "if (__field_ident.fieldType == .Stop) {" << '\n';
  indent_up();
  f_gen_ << indent() << "break;" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // now read all the fields found
  // avoid clippy::match_single_binding
  vector<t_field*>::const_iterator members_iter;
  if (members.empty()) {
    f_gen_ << indent() << "try __i_prot.skip(__allocator, __field_ident.fieldType);" << '\n';
  } else {
    f_gen_ << indent()
           << "const __field_id = __field_ident.id orelse return thrift.protocol.ProtocolError.MissingFieldId;" << '\n';
    f_gen_ << indent() << "switch (__field_id) {" << '\n'; // start match
    indent_up();

    for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
      t_field* tfield = (*members_iter);
      string member_name(zig_field_name(tfield));
      f_gen_ << indent() << zig_safe_field_id(tfield->get_key()) << " => {" << '\n';
      indent_up();
      f_gen_ << indent() << "if (__field_ident.fieldType == "
             << to_zig_field_type_enum(tfield->get_type()) << ") {" << '\n';
      indent_up();
      if (field_requires_alloc(tfield)) {
        render_struct_sync_read_field_assignment(tfield, "__temp_struct");
      } else {
        f_gen_ << indent() << "__temp_struct." << member_name << " = ";
        render_type_sync_read(tfield->get_type());
        f_gen_ << ";" << '\n';
        f_gen_ << indent() << "__temp_struct.__isset." << member_name << " = true;" << '\n';
      }
      indent_down();
      f_gen_ << indent() << "} else {" << '\n';
      indent_up();
      f_gen_ << indent() << "try __i_prot.skip(__allocator, __field_ident.fieldType);" << '\n';
      indent_down();
      f_gen_ << indent() << "}" << '\n';
      indent_down();
      f_gen_ << indent() << "}," << '\n';
    }

    // default case (skip fields)
    f_gen_ << indent() << "else => {" << '\n';
    indent_up();
    f_gen_ << indent() << "try __i_prot.skip(__allocator, __field_ident.fieldType);" << '\n';
    indent_down();
    f_gen_ << indent() << "}," << '\n';

    indent_down();
    f_gen_ << indent() << "}" << '\n'; // finish switch
  }

  f_gen_ << indent() << "try __i_prot.readFieldEnd();" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';                           // finish loop
  f_gen_ << indent() << "try __i_prot.readStructEnd();" << '\n'; // read message footer from the wire

  // apply IDL default values for fields not sent on the wire
  for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
    t_field* tfield = (*members_iter);
    if (tfield->get_value() == nullptr) {
      continue;
    }
    string member_name(zig_field_name(tfield));
    f_gen_ << indent() << "if (!__temp_struct.__isset." << member_name << ") {" << '\n';
    indent_up();
    // create the default first: if that fails, the errdefer still frees the current value
    const bool replaces_allocation = field_requires_alloc(tfield);
    const string default_name = next_const_var_name();
    if (replaces_allocation) {
      f_gen_ << indent() << "const " << default_name << ": " << field_zig_type(tfield)
             << " = ";
    } else {
      f_gen_ << indent() << "__temp_struct." << member_name << " = ";
    }
    if (field_default_value_needs_try(tfield, struct_type)) {
      f_gen_ << "try ";
    }
    render_field_default_value_rhs(tfield, struct_type);
    f_gen_ << ";" << '\n';
    if (replaces_allocation) {
      f_gen_ << indent();
      render_struct_member_deallocation(tfield, "__temp_struct");
      f_gen_ << '\n';
      f_gen_ << indent() << "__temp_struct." << member_name << " = " << default_name << ";" << '\n';
    }
    f_gen_ << indent() << "__temp_struct.__isset." << member_name << " = true;" << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
  }

  // validate required variables have been assigned
  {
    vector<std::string> conditions;
    for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
      t_field* tfield = (*members_iter);
      // Not actual_field_req: arguments are never optional in the generated type, but an older
      // client does not send the ones added since, and they keep their default value then.
      if (is_optional_when_reading_from_proto(field_req(tfield))) {
        continue;
      }
      conditions.push_back(string("__temp_struct.__isset.") + zig_field_name(tfield));
    }

    if (!conditions.empty()) {
      f_gen_ << indent() << "if (!(";
      f_gen_ << conditions[0];

      if (conditions.size() > 1) {
        for (size_t i = 1; i < conditions.size(); ++i) {
          f_gen_ << " and " << conditions[i];
        }
      }

      f_gen_ << ")) {" << '\n';
      indent_up();
      f_gen_ << indent() << "return thrift.protocol.ProtocolError.MissingField;" << '\n';
      indent_down();
      f_gen_ << indent() << "}" << '\n';
    }
  }

  // return the constructed value
  f_gen_ << indent() << "return __temp_struct;" << '\n';

  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

void t_zig_generator::render_union_sync_read(const string& union_name, t_struct* tstruct) {
  f_gen_ << indent() << "pub fn readFromProtocol(__allocator: std.mem.Allocator, __i_prot: *thrift.TProtocol) !"
         << union_name << " {" << '\n';
  indent_up();

  const vector<t_field*> members = tstruct->get_sorted_members();

  // create temporary variables to hold the
  // completed union as well as a count of fields read
  // (Zig rejects variables that are never changed, as they would be without any fields)
  if (!members.empty()) {
    f_gen_ << indent() << "var __ret: ?" << union_name << " = null;" << '\n';
    f_gen_ << indent() << "errdefer if (__ret) |*__value| __value.deinit();" << '\n';
    f_gen_ << indent() << "var __received_field_count: usize = 0;" << '\n';
  }

  // read the struct preamble
  f_gen_ << indent() << "var __structIdent = try __i_prot.readStructBegin(__allocator);" << '\n';
  f_gen_ << indent() << "defer __structIdent.deinit();" << '\n';

  // now loop through the fields we've received
  f_gen_ << indent() << "while(true) {" << '\n'; // start loop
  indent_up();

  // break out if you've found the Stop field
  f_gen_ << indent() << "var __field_ident = try __i_prot.readFieldBegin(__allocator);" << '\n';
  f_gen_ << indent() << "defer __field_ident.deinit();" << '\n';
  f_gen_ << indent() << "if (__field_ident.fieldType == thrift.protocol.TType.Stop) {" << '\n';
  indent_up();
  f_gen_ << indent() << "break;" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // now read all the fields found
  f_gen_ << indent() << "const __field_id = __field_ident.id orelse return thrift.protocol.ProtocolError.MissingFieldId;" << '\n';
  f_gen_ << indent() << "switch (__field_id) {" << '\n'; // start match
  indent_up();

  vector<t_field*>::const_iterator members_iter;
  for (members_iter = members.begin(); members_iter != members.end(); ++members_iter) {
    t_field* member = (*members_iter);
    f_gen_ << indent() << zig_safe_field_id(member->get_key()) << " => {" << '\n';
    indent_up();
    f_gen_ << indent() << "if (__field_ident.fieldType == "
           << to_zig_field_type_enum(member->get_type()) << ") {" << '\n';
    indent_up();
    f_gen_ << indent() << "if (__ret == null) {" << '\n';
    indent_up();
    // Read into a constant first: Zig sets the result while it evaluates the literal, so a failure
    // to read the value would leave a partly initialized union for the errdefer to free.
    f_gen_ << indent() << "const __read_value: " << field_zig_type(member) << " = ";
    if (is_boxed(member)) {
      f_gen_ << "try .readFromProtocol(__allocator, __i_prot)";
    } else {
      render_type_sync_read(member->get_type());
    }
    f_gen_ << ";" << '\n';
    f_gen_ << indent() << "__ret = .{ ." << zig_union_field_name(member) << " = __read_value };" << '\n';
    indent_down();
    f_gen_ << indent() << "} else {" << '\n';
    indent_up();
    f_gen_ << indent() << "try __i_prot.skip(__allocator, __field_ident.fieldType);" << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
    f_gen_ << indent() << "__received_field_count += 1;" << '\n';
    indent_down();
    f_gen_ << indent() << "} else {" << '\n';
    indent_up();
    f_gen_ << indent() << "try __i_prot.skip(__allocator, __field_ident.fieldType);" << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
    indent_down();
    f_gen_ << indent() << "}," << '\n';
  }

  // default case (skip unknown fields without affecting the count)
  f_gen_ << indent() << "else => {" << '\n';
  indent_up();
  f_gen_ << indent() << "try __i_prot.skip(__allocator, __field_ident.fieldType);" << '\n';
  indent_down();
  f_gen_ << indent() << "}," << '\n';

  indent_down();
  f_gen_ << indent() << "}" << '\n'; // finish match
  f_gen_ << indent() << "try __i_prot.readFieldEnd();" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';                           // finish loop
  f_gen_ << indent() << "try __i_prot.readStructEnd();" << '\n'; // finish reading message from wire

  if (members.empty()) {
    f_gen_ << indent() << "return .{ ._unknown = {} };" << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
    return;
  }

  // return the value or an error
  f_gen_ << indent() << "if (__received_field_count == 0) {" << '\n';
  indent_up();
  // As per thrift spec, unknown fields should be skipped
  // When a receiver doesn't recognise a new union field, the union should be initialized
  // with an unknown value. As per zig's compiler, users are forced to handle that case in
  // exhaustive switch statements, so this is safe
  f_gen_ << indent() << "return .{ ._unknown = {} };" << '\n';
  indent_down();
  f_gen_ << indent() << "} else if (__received_field_count > 1) {" << '\n';
  indent_up();
  render_thrift_error("Protocol", "UnionHasMultipleFields");
  indent_down();
  f_gen_ << indent() << "} else if (__ret) |__retval| {" << '\n';
  indent_up();
  f_gen_ << indent() << "return __retval;" << '\n';
  indent_down();
  f_gen_ << indent() << "} else unreachable;" << '\n';

  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

// Construct the zig representation of all supported types from the wire.
void t_zig_generator::render_type_sync_read(t_type* ttype, bool is_boxed) {
  (void) is_boxed;
  if (ttype->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)ttype;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_VOID:
      throw "cannot read field of type TYPE_VOID from input protocol";
    case t_base_type::TYPE_STRING:
      if (tbase_type->is_binary()) {
        f_gen_ << "try __i_prot.readBytes(__allocator)";
      } else {
        f_gen_ << "try __i_prot.readString(__allocator)";
      }
      return;
    case t_base_type::TYPE_UUID:
      f_gen_ << "try __i_prot.readUUID()";
      return;
    case t_base_type::TYPE_BOOL:
      f_gen_ << "try __i_prot.readBool()";
      return;
    case t_base_type::TYPE_I8:
      f_gen_ << "try __i_prot.readI8()";
      return;
    case t_base_type::TYPE_I16:
      f_gen_ << "try __i_prot.readI16()";
      return;
    case t_base_type::TYPE_I32:
      f_gen_ << "try __i_prot.readI32()";
      return;
    case t_base_type::TYPE_I64:
      f_gen_ << "try __i_prot.readI64()";
      return;
    case t_base_type::TYPE_DOUBLE:
      f_gen_ << "try __i_prot.readDouble()";
      return;
    default:
      throw "compiler error: unhandled type";
    }
  } else if (ttype->is_typedef()) {
    t_typedef* ttypedef = (t_typedef*)ttype;
    render_type_sync_read(ttypedef->get_type(), ttypedef->is_forward_typedef());
    return;
  } else if (ttype->is_enum() || ttype->is_struct() || ttype->is_xception() ||
      ttype->is_map() || ttype->is_list() || ttype->is_set()) {
    f_gen_ << "try .readFromProtocol(__allocator, __i_prot)";
    return;
  }

  throw "cannot read unsupported type " + ttype->get_name();
}

//-----------------------------------------------------------------------------
//
// Sync Client
//
//-----------------------------------------------------------------------------

void t_zig_generator::generate_service(t_service* tservice) {
  for (t_function* tfunc : tservice->get_functions()) {
    for (t_struct* fields : {tfunc->get_arglist(), tfunc->get_xceptions()}) {
      service_fields_.insert(fields->get_members().begin(), fields->get_members().end());
    }
  }
  render_client_result_unions(tservice);
  render_sync_client(tservice);
  render_sync_processor(tservice);
  render_service_call_structs(tservice);
}

void t_zig_generator::render_client_result_unions(t_service* tservice) {
  for (auto function: tservice->get_functions()) {
    if (function->is_oneway()) {
      continue;
    }
    render_client_result_union(tservice, function);
  }
}

void t_zig_generator::render_client_result_union(t_service* tservice, t_function* tfunc) {
  const auto service_call_result_union_name = service_call_result_struct_name(tservice, tfunc);
  const auto client_result_union_name = client_call_result_struct_name(tservice, tfunc);
  const auto error_union_name = client_result_union_name + "Error";

  t_struct* exceptions = tfunc->get_xceptions();
  const vector<t_field*>& exception_types = exceptions->get_members();
  const auto hasExceptions = !exception_types.empty();
  render_client_result_error_union(error_union_name, exceptions);

  f_gen_ << "pub const " << client_result_union_name << " = union(enum) {" << '\n';
  indent_up();
  f_gen_ << indent() << "result: "
           << to_zig_type(tfunc->get_returntype()) << "," << '\n';
  f_gen_ << indent() << "err: "
           << error_union_name << "," << '\n';

  // init()
  f_gen_ << indent() << "pub fn initFromMethodResult(__val: " << service_call_result_union_name << ") @This() {" << '\n';
  indent_up();
  f_gen_ << indent() << "switch (__val) {" << '\n';
  indent_up();
  f_gen_ << indent() << ".result => |__r| return .{ .result = __r }," << '\n';
  f_gen_ << indent() << ".err => ";
  if (!hasExceptions) {
    f_gen_ << "return .{ .err = ._unknown }" << '\n';
  } else {
    f_gen_ << "|__e| {" << '\n';
    indent_up();
    f_gen_ << indent() << "switch (__e) {" << '\n';
    indent_up();
    for (auto ex: exception_types) {
      f_gen_ << indent() << "." << zig_union_field_name(ex) << " => |__ex| return .{ .err = .{ ." << zig_union_field_name(ex) << " = __ex } }," << '\n';
    }
    f_gen_ << indent() << "._unknown => return .{ .err = ._unknown }," << '\n';

    indent_down();
    f_gen_ << indent() << "}" << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
  }
  // end switch
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  // end init function
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // deinit()
  f_gen_ << indent() << "pub fn deinit(self: *@This()) void {" << '\n';
  indent_up();
  f_gen_ << indent() << "switch (self.*) {" << '\n';
  indent_up();
  f_gen_ << indent() << ".result => ";
  if (type_requires_alloc(tfunc->get_returntype())) {
    f_gen_ << "|*__r| __r.deinit()," << '\n';
  } else {
    f_gen_ << "{}," << '\n';
  }
  f_gen_ << indent() << ".err => |*__e| {" << '\n';
  indent_up();
  f_gen_ << indent() << "__e.deinit();" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  // end switch
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  // end deinit function
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // get()
  f_gen_ << indent() << "pub fn get(self: *@This()) !" << to_zig_type(tfunc->get_returntype()) << " {" << '\n';
  indent_up();
  f_gen_ << indent() << "switch (self.*) {" << '\n';
  indent_up();
  f_gen_ << indent() << ".result => |__r| return __r," << '\n';
  f_gen_ << indent() << ".err => return error.ErrorResult," << '\n';
  // end switch
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  // end get function
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // unwrapError()
  f_gen_ << indent() << "pub fn unwrapError(self: *@This()) " << error_union_name << " {" << '\n';
  indent_up();
  f_gen_ << indent() << "switch (self.*) {" << '\n';
  indent_up();
  f_gen_ << indent() << ".err => |__e| return __e," << '\n';
  f_gen_ << indent() << ".result => unreachable," << '\n';
  // end switch
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  // end get function
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // end union
  indent_down();
  f_gen_ << indent() << "};" << '\n' << '\n';
}

void t_zig_generator::render_client_result_error_union(string union_name,
                                                             t_struct* exceptions) {
  f_gen_ << "const " << union_name << " = union(enum) {" << '\n';
  indent_up();

  // Possible values
  const vector<t_field*>& exception_types = exceptions->get_members();
  vector<t_field*>::const_iterator exception_iter;
  for (exception_iter = exception_types.begin(); exception_iter != exception_types.end();
       ++exception_iter) {
    t_field* exception_type = *exception_iter;
    f_gen_ << indent() << zig_union_field_name(exception_type) << ": "
           << to_zig_type(exception_type->get_type()) << "," << '\n';
  }
  f_gen_ << indent() << "TApplicationException: thrift.TApplicationException," << '\n';
  // the server threw an exception that this version of the IDL does not declare
  f_gen_ << indent() << "_unknown: void," << '\n';

  f_gen_ << indent() << "pub fn deinit(self: *@This()) void {" << '\n';
  indent_up();
  f_gen_ << indent() << "switch(self.*) {" << '\n';
  indent_up();
  f_gen_ << indent() << "._unknown => {}," << '\n';
  f_gen_ << indent() << "inline else => |*__e| { __e.deinit(); }" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  indent_down();
  f_gen_ << indent() << "};" << '\n' << '\n';
}

void t_zig_generator::render_service_call_structs(t_service* tservice) {
  const std::vector<t_function*> functions = tservice->get_functions();
  std::vector<t_function*>::const_iterator func_iter;

  // thrift args for service calls are packed
  // into a struct that's transmitted over the wire, so
  // generate structs for those too
  //
  // thrift returns are *also* packed into a struct
  // that's passed over the wire, so, generate the struct
  // for that too. Note that this result struct *also*
  // contains the exceptions as well
  for (func_iter = functions.begin(); func_iter != functions.end(); ++func_iter) {
    t_function* tfunc = (*func_iter);
    render_service_call_args_struct(tservice, tfunc);
    if (!tfunc->is_oneway()) {
      render_service_call_result_value_struct(tservice, tfunc);
    }
  }
}

void t_zig_generator::render_sync_client(t_service* tservice) {
  render_type_comment(tservice->get_name() + " service client"); // note: use *original* name
  render_sync_client_struct(tservice);
}

void t_zig_generator::render_sync_client_fields_and_init_fn(t_service* tservice) {

  // render the definition for the client struct
  f_gen_ << indent() << "__allocator: std.mem.Allocator," << '\n';
  f_gen_ << indent() << "__i_prot: *thrift.TProtocol," << '\n';
  f_gen_ << indent() << "__o_prot: *thrift.TProtocol," << '\n';
  f_gen_ << indent() << "__sequence_number: i32," << '\n';
  f_gen_ << '\n';

  render_sync_client_lifecycle_functions(tservice);
  f_gen_ << '\n';
}

void t_zig_generator::render_sync_client_lifecycle_functions(t_service* tservice) {
  f_gen_ << indent()
         << "pub fn init(__allocator: std.mem.Allocator, __input_protocol: *thrift.TProtocol, __output_protocol: "
            "*thrift.TProtocol) "
         << zig_sync_client_trait_name(tservice) << " {" << '\n';
  indent_up();
  f_gen_ << indent()
         << "return .{ .__allocator = __allocator, .__i_prot = __input_protocol, .__o_prot = "
            "__output_protocol, .__sequence_number = 0 };"
         << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  f_gen_ << '\n';

  f_gen_ << indent() << "fn __increment_sequence_number(self: *@This()) i32 {" << '\n';
  indent_up();
  f_gen_ << indent() << "self.__sequence_number = @addWithOverflow(self.__sequence_number, 1)[0];"
         << '\n';
  f_gen_ << indent() << "return self.__sequence_number;" << '\n';
  indent_down();
  f_gen_ << indent() << '}' << '\n';
}

void t_zig_generator::render_sync_client_struct(t_service* tservice) {
  f_gen_ << "pub const " << zig_sync_client_trait_name(tservice) << " = struct {" << '\n';
  indent_up();

  render_sync_client_fields_and_init_fn(tservice);

  for (const auto& entry : collect_service_functions(tservice)) {
    render_sync_send_recv_wrapper(entry.first, entry.second);
  }

  indent_down();
  f_gen_ << "};" << '\n';
  f_gen_ << '\n';
}

void t_zig_generator::render_sync_send_recv_wrapper(t_service* tservice, t_function* tfunc) {
  string func_name = service_call_client_function_name(tfunc);
  string func_decl_args = zig_sync_service_call_declaration(tfunc);
  string func_call_args = zig_sync_service_call_invocation(tfunc);

  f_gen_ << indent() << "pub fn " << func_name << func_decl_args << " ";
  if (tfunc->is_oneway()) {
    f_gen_ << "!void";
  } else {
    const auto client_result_union_name = client_call_result_struct_name(tservice, tfunc);
    f_gen_ << "!" << client_result_union_name;
  }
  f_gen_ << " {" << '\n';
  indent_up();

  render_sync_send(tservice, tfunc);
  if (!tfunc->is_oneway()) {
    render_sync_recv(tservice, tfunc);
  }

  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

void t_zig_generator::message_identifier_creation(const string& allocator_var,
                                                  const string& name,
                                                  const string& msg_type,
                                                  const string& sequence_number_var) {
  f_gen_ << "thrift.protocol.TMessageIdentifier{\n";
  indent_up();
  f_gen_ << indent() << ".allocator = " << allocator_var << "," << '\n'
         << indent() << ".name = &\"" << name << "\".*," << '\n'
         << indent() << ".msgType = ." << msg_type << "," << '\n'
         << indent() << ".sequenceNumber = " << sequence_number_var << '\n';
  indent_down();
  f_gen_ << indent() << "}";
}

void t_zig_generator::struct_identifier_creation(const string& allocator_var, const string& name) {
  f_gen_ << "thrift.protocol.TStructIdentifier{\n";
  indent_up();
  f_gen_ << indent() << ".allocator = " << allocator_var << "," << '\n'
         << indent() << ".name = &\"" << name << "\".*," << '\n';
  indent_down();
  f_gen_ << indent() << "}";
}

void t_zig_generator::field_identifier_creation(const string& allocator_var,
                                                const string& name,
                                                const string& field_type,
                                                const string& id_var) {
  f_gen_ << "thrift.protocol.TFieldIdentifier{\n";
  indent_up();
  f_gen_ << indent() << ".allocator = " << allocator_var << "," << '\n'
         << indent() << ".name = &\"" << name << "\".*," << '\n'
         << indent() << ".fieldType = " << field_type << "," << '\n'
         << indent() << ".id = " << id_var << '\n';
  indent_down();
  f_gen_ << indent() << "}";
}

void t_zig_generator::render_sync_send(t_service* tservice, t_function* tfunc) {
  f_gen_ << indent() << "{" << '\n';
  indent_up();

  // increment the sequence number and generate the call header
  string message_type = tfunc->is_oneway() ? "OneWay" : "Call";
  f_gen_ << indent() << "const __sequenceNumber = self.__increment_sequence_number();" << '\n';
  f_gen_ << indent() << "const __message_ident = ";
  message_identifier_creation("self.__allocator", tfunc->get_name(), message_type, "__sequenceNumber");
  f_gen_ << ";" << '\n';
  // pack the arguments into the containing struct that we'll write out over the wire
  // note that this struct is generated even if we have 0 args
  ostringstream struct_definition;
  vector<t_field*> members = tfunc->get_arglist()->get_sorted_members();
  const vector<string> parameters = zig_parameter_names(tfunc->get_arglist());
  for (size_t i = 0; i < members.size(); ++i) {
    struct_definition << "." << zig_field_name(members[i]) << " = " << parameters[i] << ", ";
  }
  string struct_fields = struct_definition.str();
  if (struct_fields.size() > 0) {
    struct_fields = struct_fields.substr(0, struct_fields.size() - 2); // strip trailing comma
  }
  f_gen_ << indent() << "var __call_args = " << service_call_args_struct_name(tservice, tfunc) << "{ "
         << struct_fields << " };" << '\n';
  // write everything over the wire
  f_gen_ << indent() << "try self.__o_prot.writeMessageBegin(__message_ident);" << '\n';
  f_gen_ << indent() << "try __call_args.writeToProtocol(self.__o_prot);"
         << '\n'; // written even if we have 0 args
  f_gen_ << indent() << "try self.__o_prot.writeMessageEnd();" << '\n';
  f_gen_ << indent() << "try self.__o_prot.flush();" << '\n';

  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

void t_zig_generator::render_sync_recv(t_service* tservice, t_function* tfunc) {
  f_gen_ << indent() << "{" << '\n';
  indent_up();

  f_gen_ << indent() << "var __message_ident = try self.__i_prot.readMessageBegin(self.__allocator);"
         << '\n';
  f_gen_ << indent() << "defer __message_ident.deinit();" << '\n';
  f_gen_ << indent()
         << "try thrift.internal.verifyExpectedSequenceNumber(self.__sequence_number, "
            "__message_ident.sequenceNumber);"
         << '\n';
  // Look for an exception before checking the name: a multiplexed server that does not know the
  // service answers with the full "service:method" name.
  f_gen_ << indent() << "if (__message_ident.msgType == thrift.TMessageType.Exception) {" << '\n';
  indent_up();
  f_gen_ << indent()
         << "const __remote_error = "
            "try thrift.TApplicationException.readFromProtocol(self.__allocator, self.__i_prot);"
         << '\n';
  f_gen_ << indent() << "try self.__i_prot.readMessageEnd();" << '\n';
  f_gen_ << indent() << "return .{ .err = .{ .TApplicationException = __remote_error } };" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  f_gen_ << indent() << "try thrift.internal.verifyExpectedServiceCall(&\"" << tfunc->get_name()
         << "\".*, __message_ident.name);" << '\n'; // note: use *original* name
  f_gen_ << indent()
         << "try thrift.internal.verifyExpectedMessageType(thrift.TMessageType.Reply, __message_ident.msgType);"
         << '\n';
  f_gen_ << indent() << "const __result = try ";
  f_gen_ << service_call_result_struct_name(tservice, tfunc)
         << ".readFromProtocol(self.__allocator, self.__i_prot);" << '\n';
  f_gen_ << indent() << "try self.__i_prot.readMessageEnd();" << '\n';
  f_gen_ << indent() << "return .initFromMethodResult(__result);" << '\n';

  indent_down();
  f_gen_ << indent() << "}" << '\n';
}

string t_zig_generator::zig_sync_service_handler_interface_call_declaration(t_function* tfunc) {
  ostringstream func_args;

  func_args << "(self: *anyopaque";

  if (has_args(tfunc)) {
    func_args << ", "; // put comma after "self"
    func_args << struct_to_declaration(tfunc->get_arglist(), T_ARGS);
  }

  func_args << ")";
  return func_args.str();
}

string t_zig_generator::zig_sync_service_call_declaration(t_function* tfunc, string self_type) {
  ostringstream func_args;

  func_args << "(self: " << self_type;

  if (has_args(tfunc)) {
    func_args << ", "; // put comma after "self"
    func_args << struct_to_declaration(tfunc->get_arglist(), T_ARGS);
  }

  func_args << ")";
  return func_args.str();
}

string t_zig_generator::zig_sync_service_handler_interface_call_invocation(
    t_function* tfunc,
    const string& self_name,
    const string& field_prefix) {
  ostringstream func_args;
  func_args << "(" << self_name;

  if (has_args(tfunc)) {
    func_args << ", ";
    func_args << struct_to_invocation(tfunc->get_arglist(), field_prefix);
  }

  func_args << ")";
  return func_args.str();
}

string t_zig_generator::zig_sync_service_call_invocation(t_function* tfunc,
                                                         const string& field_prefix) {
  ostringstream func_args;
  func_args << "(";

  if (has_args(tfunc)) {
    func_args << struct_to_invocation(tfunc->get_arglist(), field_prefix);
  }

  func_args << ")";
  return func_args.str();
}

string t_zig_generator::struct_to_declaration(t_struct* tstruct,
                                              t_zig_generator::e_struct_type struct_type) {
  ostringstream args;
  const vector<string> parameters = zig_parameter_names(tstruct);

  bool first_arg = true;
  std::vector<t_field*> fields = tstruct->get_sorted_members();
  std::vector<t_field*>::iterator field_iter;
  for (field_iter = fields.begin(); field_iter != fields.end(); ++field_iter) {
    t_field* tfield = (*field_iter);
    t_field::e_req field_req = actual_field_req(tfield, struct_type);
    string zig_type = to_zig_type(tfield->get_type());
    zig_type
        = is_optional_when_reading_from_proto(field_req) ? "?" + zig_type : zig_type;

    if (first_arg) {
      first_arg = false;
    } else {
      args << ", ";
    }

    args << parameters[field_iter - fields.begin()] << ": " << zig_type;
  }

  return args.str();
}

string t_zig_generator::struct_to_invocation(t_struct* tstruct, const string& field_prefix) {
  ostringstream args;
  const vector<string> parameters = zig_parameter_names(tstruct);

  bool first_arg = true;
  std::vector<t_field*> fields = tstruct->get_sorted_members();
  std::vector<t_field*>::iterator field_iter;
  for (field_iter = fields.begin(); field_iter != fields.end(); ++field_iter) {
    t_field* tfield = (*field_iter);

    if (first_arg) {
      first_arg = false;
    } else {
      args << ", ";
    }

    if (field_prefix.empty()) {
      args << parameters[field_iter - fields.begin()];
    } else {
      args << field_prefix << zig_field_name(tfield);
    }
  }

  return args.str();
}

void t_zig_generator::render_service_call_args_struct(t_service* tservice, t_function* tfunc) {
  string args_struct_name(service_call_args_struct_name(tservice, tfunc));
  render_struct(args_struct_name, tfunc->get_arglist(), t_zig_generator::T_ARGS);
}

void t_zig_generator::render_service_call_result_error_union(string union_name,
                                                             t_struct* exceptions) {
  f_gen_ << "const " << union_name << " = union(enum) {" << '\n';
  indent_up();

  // Possible values
  const vector<t_field*>& exception_types = exceptions->get_members();
  vector<t_field*>::const_iterator exception_iter;
  for (exception_iter = exception_types.begin(); exception_iter != exception_types.end();
       ++exception_iter) {
    t_field* exception_type = *exception_iter;
    f_gen_ << indent() << zig_union_field_name(exception_type) << ": "
           << to_zig_type(exception_type->get_type()) << "," << '\n';
  }
  f_gen_ << indent() << "_unknown: void," << '\n';

  f_gen_ << indent() << "pub fn deinit(self: *@This()) void {" << '\n';
  indent_up();
  f_gen_ << indent() << "switch(self.*) {" << '\n';
  indent_up();
  f_gen_ << indent() << "._unknown => {}," << '\n';
  f_gen_ << indent() << "inline else => |*__e| { __e.deinit(); }" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // read function: returns null, without reading, for a field that is not a declared exception
  f_gen_ << indent()
         << "pub fn readFromProtocol(__allocator: std.mem.Allocator, __fieldId: i16, __fieldType: thrift.protocol.TType, "
            "__iProt: *thrift.TProtocol) !?@This() {"
         << '\n';
  indent_up();
  f_gen_ << indent() << "if (__fieldType != thrift.protocol.TType.Struct) return null;" << '\n';
  f_gen_ << indent() << "switch (__fieldId) {" << '\n';
  indent_up();
  for (exception_iter = exception_types.begin(); exception_iter != exception_types.end();
       ++exception_iter) {
    t_field* exception_type = *exception_iter;
    f_gen_ << indent() << exception_type->get_key() << " => {" << '\n';
    indent_up();
    f_gen_ << indent() << "return .{" << '\n';
    indent_up();
    f_gen_ << indent() << "." << zig_union_field_name(exception_type) << " = try "
           << to_zig_type(exception_type->get_type()) << ".readFromProtocol(__allocator, __iProt),"
           << '\n';
    indent_down();
    f_gen_ << indent() << "};" << '\n';
    indent_down();
    f_gen_ << indent() << "}," << '\n';
  }
  f_gen_ << indent() << "else => {" << '\n';
  indent_up();
  f_gen_ << indent() << "return null;" << '\n';
  indent_down();
  f_gen_ << indent() << "}," << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // write function
  f_gen_ << indent() << "pub fn writeToProtocol(self: *const @This(), __oProt: *thrift.TProtocol) !void {"
         << '\n';
  indent_up();
  f_gen_ << indent() << "switch (self.*) {" << '\n';
  indent_up();
  for (exception_iter = exception_types.begin(); exception_iter != exception_types.end();
       ++exception_iter) {
    t_field* exception_type = *exception_iter;
    f_gen_ << indent() << "." << zig_union_field_name(exception_type) << " => |*__eVal| {" << '\n';
    indent_up();
    f_gen_ << indent() << "try __oProt.writeFieldBegin(";
    field_identifier_creation("undefined", exception_type->get_name(), "thrift.protocol.TType.Struct",
                              std::to_string(exception_type->get_key()));
    f_gen_ << ");" << '\n';
    f_gen_ << indent() << "try __eVal.writeToProtocol(__oProt);" << '\n';
    f_gen_ << indent() << "try __oProt.writeFieldEnd();" << '\n';
    // end case
    indent_down();
    f_gen_ << indent() << "}," << '\n';
  }
  f_gen_ << indent() << "._unknown => return error.UnexpectedErrorResult," << '\n';
  // end switch
  indent_down();
  f_gen_ << indent() << "}" << '\n';
  // end function
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  indent_down();
  f_gen_ << "};" << '\n' << '\n';
}

void t_zig_generator::render_service_call_result_value_struct(t_service* tservice,
                                                              t_function* tfunc) {
  string result_struct_name = service_call_result_struct_name(tservice, tfunc);
  string result_value_name = to_zig_type(tfunc->get_returntype());
  string result_error_union_name = result_struct_name + "Error";

  t_struct* exceptions = tfunc->get_xceptions();
  const vector<t_field*>& exception_types = exceptions->get_members();
  const auto hasExceptions = !exception_types.empty();
  if (hasExceptions) {
    render_service_call_result_error_union(result_error_union_name, exceptions);
  }

  f_gen_ << "pub const " << result_struct_name << " = thrift.ServiceCallResult(";
  f_gen_ << result_value_name << ", ";
  if (hasExceptions) {
    f_gen_ << result_error_union_name;
  } else {
    f_gen_ << "void";
  }
  f_gen_ << ", &\"" << result_struct_name << "\".*);" << '\n' << '\n';
}

//-----------------------------------------------------------------------------
//
// Sync Processor
//
//-----------------------------------------------------------------------------

void t_zig_generator::render_sync_processor(t_service* tservice) {
  render_type_comment(tservice->get_name() + " service processor"); // note: use *original* name
  render_sync_handler_interface(tservice);
  render_sync_processor_definition_and_impl(tservice);
}

void t_zig_generator::render_sync_handler_interface(t_service* tservice) {
  const std::vector<std::pair<t_service*, t_function*>> functions = collect_service_functions(tservice);
  std::vector<std::pair<t_service*, t_function*>>::const_iterator func_iter;

  render_zigdoc((t_doc*)tservice);
  f_gen_ << "pub const " << zig_sync_handler_interface_name(tservice) << " = struct {" << '\n';
  indent_up();
  f_gen_ << indent() << "__ptr: *anyopaque," << '\n';
  // Fn pointers
  for (func_iter = functions.begin(); func_iter != functions.end(); ++func_iter) {
    t_function* tfunc = (*func_iter).second;
    string func_name = service_call_handler_function_name(tfunc);
    string func_args = zig_sync_service_handler_interface_call_declaration(tfunc);
    string func_return
        = tfunc->is_oneway() ? "void" : service_call_result_struct_name(func_iter->first, tfunc);
    f_gen_ << indent() << "__" << func_name << "Fn: *const fn" << func_args << " anyerror!" << func_return
           << "," << '\n';
  }

  // init function
  f_gen_ << indent() << "pub fn init(__ptr: anytype) @This() {" << '\n';
  indent_up();
  if (!functions.empty()) { // Zig does not allow unused constants
    f_gen_ << indent() << "const __T = @TypeOf(__ptr);" << '\n';
    f_gen_ << indent() << "const __ptr_info = @typeInfo(__T);" << '\n';

    f_gen_ << indent() << "const __gen = struct {" << '\n';
    indent_up();
    for (func_iter = functions.begin(); func_iter != functions.end(); ++func_iter) {
      t_function* tfunc = func_iter->second;
      string func_name = service_call_handler_function_name(tfunc);
      string func_args = zig_sync_service_call_declaration(tfunc, "*anyopaque");
      string call_parameters
          = zig_sync_service_handler_interface_call_invocation(tfunc, "__realSelf", "");
      string func_return
          = tfunc->is_oneway() ? "void" : service_call_result_struct_name(func_iter->first, tfunc);
      f_gen_ << indent() << "fn " << func_name << func_args << " !" << func_return << " {" << '\n';
      indent_up();
      /* const self: T = @ptrCast(@alignCast(pointer));
         return ptr_info.@"pointer".child.deinit(self); */
      f_gen_ << indent() << "const __realSelf: __T = @ptrCast(@alignCast(self));" << '\n';
      f_gen_ << indent() << "return try __ptr_info.@\"pointer\".child." << func_name << call_parameters
             << ';' << '\n';
      indent_down();
      f_gen_ << indent() << "}" << '\n';
    }
    // end gen struct
    indent_down();
    f_gen_ << indent() << "};" << '\n';
  }

  f_gen_ << indent() << "return .{" << '\n';
  indent_up();
  f_gen_ << indent() << ".__ptr = __ptr," << '\n';
  for (func_iter = functions.begin(); func_iter != functions.end(); ++func_iter) {
    t_function* tfunc = func_iter->second;
    string func_name = service_call_handler_function_name(tfunc);
    f_gen_ << indent() << ".__" << func_name << "Fn" << " = __gen." << func_name << ',' << '\n';
  }
  // end return
  indent_down();
  f_gen_ << indent() << "};" << '\n';

  // end init
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // Methods
  for (func_iter = functions.begin(); func_iter != functions.end(); ++func_iter) {
    t_function* tfunc = func_iter->second;
    string func_name = service_call_handler_function_name(tfunc);
    string func_args = zig_sync_service_call_declaration(tfunc);
    string call_parameters
        = zig_sync_service_handler_interface_call_invocation(tfunc, "self.__ptr", "");
    string func_return
        = tfunc->is_oneway() ? "void" : service_call_result_struct_name(func_iter->first, tfunc);
    ;
    render_zigdoc((t_doc*)tfunc);
    f_gen_ << indent() << "fn " << func_name << func_args << " !" << func_return << " {" << '\n';
    indent_up();
    f_gen_ << indent() << "return try self.__" << func_name << "Fn" << call_parameters << ";" << '\n';
    indent_down();
    f_gen_ << indent() << "}" << '\n';
  }
  indent_down();
  f_gen_ << indent() << "};" << '\n';
  f_gen_ << '\n';
}

void t_zig_generator::render_sync_processor_definition_and_impl(t_service* tservice) {
  string service_processor_name = zig_sync_processor_name(tservice);
  string handler_interface_name = zig_sync_handler_interface_name(tservice);

  // struct
  f_gen_ << indent() << "pub const " << service_processor_name << " = struct {" << '\n';
  indent_up();
  f_gen_ << indent() << "allocator: std.mem.Allocator" << ",\n";
  f_gen_ << indent() << "handler: *" << handler_interface_name << ",\n";

  for (const auto& entry : collect_service_functions(tservice)) {
    render_sync_process_function(entry.first, entry.second, handler_interface_name);
  }

  f_gen_ << '\n';

  f_gen_ << indent()
         << "pub fn process(self: *@This(), __i_prot: *thrift.TProtocol, __o_prot: *thrift.TProtocol) "
            "!void {"
         << '\n';
  indent_up();

  f_gen_ << indent() << "var __message_ident = try __i_prot.readMessageBegin(self.allocator);" << '\n';
  f_gen_ << indent() << "defer __message_ident.deinit();" << '\n';

  f_gen_ << indent() << "const __res = result: {" << '\n'; // [sigh] explicit deref coercion
  indent_up();
  f_gen_ << indent();
  render_process_match_statements(tservice);
  f_gen_ << "{" << '\n';
  indent_up();
  f_gen_ << indent() << "try __i_prot.skip(self.allocator, .Struct);" << '\n';
  f_gen_ << indent() << "try __i_prot.readMessageEnd();" << '\n';
  f_gen_ << indent() << "break :result thrift.ApplicationError.UnknownMethod;" << '\n';
  indent_down();
  f_gen_ << indent() << "}" << '\n';

  indent_down();
  f_gen_ << indent() << "};" << '\n';
  f_gen_ << indent()
         << "try thrift.server.finishProcess(self.allocator, __message_ident, __res, __o_prot);"
         << '\n';

  indent_down();
  f_gen_ << indent() << "}" << '\n';

  // interface fn
  f_gen_ << indent() << "pub fn interface(self: *@This()) thrift.TProcessor {" << '\n';
  indent_up();

  f_gen_ << indent() << "return .init(self);" << '\n';

  indent_down();
  f_gen_ << indent() << "}" << '\n';

  indent_down();
  f_gen_ << indent() << "};" << '\n';
  f_gen_ << '\n';
}

std::vector<std::pair<t_service*, t_function*>> t_zig_generator::collect_service_functions(
    t_service* tservice) {
  std::vector<std::pair<t_service*, t_function*>> functions;
  for (t_service* current = tservice; current != nullptr; current = current->get_extends()) {
    for (auto f : current->get_functions()) {
      functions.emplace_back(current, f);
    }
  }
  return functions;
}

void t_zig_generator::render_process_match_statements(t_service* tservice) {
  for (const auto& entry : collect_service_functions(tservice)) {
    t_function* tfunc = entry.second;
    f_gen_ << "if (std.mem.eql(u8, __message_ident.name, \"" << tfunc->get_name() << "\")) {"
           << '\n'; // note: use *original* name
    indent_up();
    f_gen_ << indent() << "break :result self.process_" << tfunc->get_name()
           << "(__message_ident.sequenceNumber, __i_prot, __o_prot);" << '\n';
    indent_down();
    f_gen_ << indent() << "} else ";
  }
}

void t_zig_generator::render_sync_process_function(t_service* tservice,
                                                   t_function* tfunc,
                                                   const string& handler_type) {
  (void)handler_type;

  string sequence_number_param("__incoming_sequence_number");
  string output_protocol_param("__o_prot");
  string method_result_type = service_call_result_struct_name(tservice, tfunc);

  if (tfunc->is_oneway()) {
    sequence_number_param = "_";
    output_protocol_param = "_";
  }

  f_gen_ << indent() << "pub fn process_" << tfunc->get_name()
         << "(self: *@This(), " << sequence_number_param << ": i32, "
         << "__i_prot: *thrift.TProtocol, " << output_protocol_param << ": *thrift.TProtocol) "
         << "!void {" << '\n';

  indent_up();

  // *always* read arguments from the input protocol
  f_gen_ << indent() << (has_non_void_args(tfunc) ? "var __args" : "_") << " = "
         << service_call_args_struct_name(tservice, tfunc)
         << ".readFromProtocol(self.allocator, __i_prot) catch return thrift.server.InboundReadFailed.InboundReadFailed;"
         << '\n';

  f_gen_ << indent() << "__i_prot.readMessageEnd() catch return thrift.server.InboundReadFailed.InboundReadFailed;"
         << '\n';

  if (has_non_void_args(tfunc)) {
    f_gen_ << indent() << "defer __args.deinit();" << '\n';
  }

  if (tfunc->is_oneway()) {
    f_gen_ << indent() << "self.handler." << service_call_handler_function_name(tfunc)
           << zig_sync_service_call_invocation(tfunc, "__args.")
           << " catch |__err| return thrift.server.handlerError(__err);" << '\n';
  } else {
    f_gen_ << indent() << "var __result = self.handler." << service_call_handler_function_name(tfunc)
           << zig_sync_service_call_invocation(tfunc, "__args.")
           << " catch |__err| return thrift.server.handlerError(__err);" << '\n';
  }

  if (!tfunc->is_oneway()) {
    f_gen_ << indent() << "defer __result.deinit();" << '\n';
    f_gen_ << indent() << "const __message_ident = ";
    message_identifier_creation("self.allocator", tfunc->get_name(), "Reply",
                                "__incoming_sequence_number");
    f_gen_ << ";" << '\n';
    f_gen_ << indent() << "try thrift.server.writeReply(__message_ident, &__result, __o_prot);" << '\n';
  }

  indent_down();
  f_gen_ << indent() << "}" << '\n'; // end function
}

//-----------------------------------------------------------------------------
//
// Utility
//
//-----------------------------------------------------------------------------

void t_zig_generator::render_struct_member_empty_allocation(t_type* ttype) {
  if (ttype->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)ttype;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_STRING:
      if (tbase_type->is_binary()) {
        f_gen_ << "thrift.BinaryBytes.initDefault(__allocator)";
      } else {
        f_gen_ << "thrift.String.initDefault(__allocator)";
      }
      break;
    default:
      throw "compiler error: unhandled type empty alloc";
    }
  } else if (ttype->is_typedef()) {
    t_typedef* ttypedef = (t_typedef*)ttype;
    render_struct_member_empty_allocation(ttypedef->get_type());
  } else if (ttype->is_struct() || ttype->is_xception()) {
    f_gen_ << to_zig_type(ttype) << ".initDefault(__allocator)";
  } else if (ttype->is_map() || ttype->is_set() || ttype->is_list()) {
    f_gen_ << to_zig_type(ttype) << ".init(__allocator)";
  } else {
    throw "compiler error: unhandled type empty alloc";
  }
}

void t_zig_generator::render_variable_default_value(t_type* ttype) {
  if (ttype->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)ttype;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_VOID:
      f_gen_ << "{}";
      return;
    case t_base_type::TYPE_STRING:
      render_struct_member_empty_allocation(ttype);
      return;
    case t_base_type::TYPE_UUID:
      f_gen_ << ".empty";
      return;
    case t_base_type::TYPE_BOOL:
      f_gen_ << "false";
      return;
    case t_base_type::TYPE_I8:
      f_gen_ << "0";
      return;
    case t_base_type::TYPE_I16:
      f_gen_ << "0";
      return;
    case t_base_type::TYPE_I32:
      f_gen_ << "0";
      return;
    case t_base_type::TYPE_I64:
      f_gen_ << "0";
      return;
    case t_base_type::TYPE_DOUBLE:
      f_gen_ << "0.0";
      return;
    default:
      throw "compiler error: unhandled type";
    }
  } else if (ttype->is_typedef()) {
    t_typedef* ttypedef = (t_typedef*)ttype;
    render_variable_default_value(ttypedef->get_type());
    return;
  } else if (ttype->is_enum()) {
    t_enum* e = (t_enum*)ttype;
    auto enum_constants = e->get_constants();
    if (enum_constants.empty()) {
      f_gen_ << "@enumFromInt(0)";
    } else {
      f_gen_ << "." << zig_safe_name(enum_constants[0]->get_name());
    }
    return;
  } else if (ttype->is_struct() || ttype->is_xception()) {
    f_gen_ << to_zig_type(ttype) << ".initDefault(__allocator)";
    return;
  } else if (ttype->is_map() || ttype->is_set() || ttype->is_list()) {
    render_struct_member_empty_allocation(ttype);
    return;
  } else {
    throw "compiler error: unhandled type" + ttype->get_name();
  }
}

void t_zig_generator::render_struct_member_equality_comparison(t_type* ttype, const string& member_name, const string& self_prefix, const string& other_prefix) {
  if (ttype->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)ttype;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_VOID:
      return;
    case t_base_type::TYPE_STRING:
    case t_base_type::TYPE_UUID:
      f_gen_ << self_prefix << member_name << ".eql(" << other_prefix << member_name << ")";
      return;
    case t_base_type::TYPE_BOOL:
    case t_base_type::TYPE_I8:
    case t_base_type::TYPE_I16:
    case t_base_type::TYPE_I32:
    case t_base_type::TYPE_I64:
    case t_base_type::TYPE_DOUBLE:
      f_gen_ << self_prefix << member_name << " == " << other_prefix << member_name;
      return;
    default:
      throw "compiler error: unhandled type";
    }
  } else if (ttype->is_typedef()) {
    t_typedef* ttypedef = (t_typedef*)ttype;
    render_struct_member_equality_comparison(ttypedef->get_type(), member_name, self_prefix, other_prefix);
    return;
  } else if (ttype->is_enum()) {
    f_gen_ << self_prefix << member_name << " == " << other_prefix << member_name;
    return;
  } else if (ttype->is_struct() || ttype->is_xception()) {
    f_gen_ << self_prefix << member_name << ".eql(" << other_prefix << member_name << ")";
    return;
  } else if (ttype->is_map() || ttype->is_set() || ttype->is_list()) {
    f_gen_ << self_prefix << member_name << ".eql(" << other_prefix << member_name << ")";
    return;
  } else {
    throw "compiler error: unhandled type" + ttype->get_name();
  }
}

bool t_zig_generator::render_struct_member_clone_invocation(t_type* ttype, const string& member_name, const string& self_prefix) {
  if (ttype->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)ttype;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_VOID:
      f_gen_ << "{}";
      return false;
    case t_base_type::TYPE_STRING:
    case t_base_type::TYPE_UUID:
      f_gen_ << "try " << self_prefix << member_name << ".clone(__allocator)";
      return true;
    case t_base_type::TYPE_BOOL:
    case t_base_type::TYPE_I8:
    case t_base_type::TYPE_I16:
    case t_base_type::TYPE_I32:
    case t_base_type::TYPE_I64:
    case t_base_type::TYPE_DOUBLE:
      f_gen_ << self_prefix << member_name;
      return false;
    default:
      throw "compiler error: unhandled type";
    }
  } else if (ttype->is_typedef()) {
    t_typedef* ttypedef = (t_typedef*)ttype;
    return render_struct_member_clone_invocation(ttypedef->get_type(), member_name, self_prefix);
  } else if (ttype->is_enum()) {
    f_gen_ << self_prefix << member_name;
    return false;
  } else if (ttype->is_struct() || ttype->is_xception()) {
    f_gen_ << "try " << self_prefix << member_name << ".clone(__allocator)";
    return true;
  } else if (ttype->is_map() || ttype->is_set() || ttype->is_list()) {
    f_gen_ << "try " << self_prefix << member_name << ".clone(__allocator)";
    return true;
  } else {
    throw "compiler error: unhandled type" + ttype->get_name();
  }
}

void t_zig_generator::render_struct_sync_read_field_assignment(t_field* member,
                                                               const string& var_name) {
  string member_name(zig_field_name(member));
  const string temp_var = "__read_value";
  t_type* true_type = get_true_type(member->get_type());

  f_gen_ << indent() << "const " << temp_var << " = ";
  if (true_type->is_base_type() && !is_boxed(member)) {
    render_type_sync_read(member->get_type());
  } else {
    f_gen_ << "try " << field_zig_type(member) << ".readFromProtocol(__allocator, __i_prot)";
  }
  f_gen_ << ";" << '\n';
  f_gen_ << indent();
  render_struct_member_deallocation(member, var_name);
  f_gen_ << '\n';
  f_gen_ << indent() << var_name << "." << member_name << " = " << temp_var << ";" << '\n';
  f_gen_ << indent() << var_name << ".__isset." << member_name << " = true;" << '\n';
}

void t_zig_generator::render_struct_member_deallocation(t_field* member, const string& var_name) {
  string member_name(zig_field_name(member));
  const string local_name("__field_value");
  t_type* ttype = get_true_type(member->get_type());

  if (field_req(member) == t_field::T_OPTIONAL) {
    f_gen_ << "if (" << var_name << "." << member_name << ") |*" << local_name << "| {" << '\n';
    indent_up();
    f_gen_ << indent();
    member_name = local_name;
  } else {
    member_name = var_name + "." + member_name;
  }

  if (is_boxed(member)) {
    f_gen_ << member_name << ".deinit();";
  } else if (ttype->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)ttype;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_STRING:
      f_gen_ << member_name << ".deinit();";
      break;
    default:
      throw "compiler error: unhandled type empty alloc";
    }
  } else if (ttype->is_struct()) {
    f_gen_ << member_name << ".deinit();";
  } else if (ttype->is_xception()) {
    f_gen_ << member_name << ".deinit();";
  } else if (ttype->is_map()) {
    f_gen_ << member_name << ".deinit();";
  } else if (ttype->is_set()) {
    f_gen_ << member_name << ".deinit();";
  } else if (ttype->is_list()) {
    f_gen_ << member_name << ".deinit();";
  } else {
    throw "compiler error: unhandled type empty alloc";
  }

  if (field_req(member) == t_field::T_OPTIONAL) {
    f_gen_ << '\n';
    indent_down();
    f_gen_ << indent() << "}";
  }
}

void t_zig_generator::render_type_comment(const string& type_name) {
  f_gen_ << "//" << '\n';
  f_gen_ << "// " << type_name << '\n';
  f_gen_ << "//" << '\n';
  f_gen_ << '\n';
}

void t_zig_generator::render_zigdoc(t_doc* tdoc) {
  if (!tdoc->has_doc()) {
    return;
  }

  // Zig rejects control characters in comments.
  string doc;
  for (const char c : tdoc->get_doc()) {
    if (c == '\t') {
      doc += "    ";
    } else if (c == '\n' || (static_cast<unsigned char>(c) >= 0x20 && c != 0x7f)) {
      doc += c;
    }
  }
  generate_docstring_comment(f_gen_, "", "// ", doc, "");
}

void t_zig_generator::render_thrift_error(const string& error_kind, const string& error_name) {
  f_gen_ << indent() << "return thrift.protocol." << error_kind << "Error." << error_name << ';' << '\n';
}

string t_zig_generator::to_zig_type(t_type* ttype) {
  // ttype = get_true_type(ttype); <-- recurses through as many typedef layers as necessary
  if (ttype->is_base_type()) {
    t_base_type* tbase_type = ((t_base_type*)ttype);
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_VOID:
      return "void";
    case t_base_type::TYPE_STRING:
      if (tbase_type->is_binary()) {
        return "thrift.BinaryBytes";
      } else {
        return "thrift.String";
      }
    case t_base_type::TYPE_UUID:
      return "thrift.UUID";
    case t_base_type::TYPE_BOOL:
      return "bool";
    case t_base_type::TYPE_I8:
      return "i8";
    case t_base_type::TYPE_I16:
      return "i16";
    case t_base_type::TYPE_I32:
      return "i32";
    case t_base_type::TYPE_I64:
      return "i64";
    case t_base_type::TYPE_DOUBLE:
      return "f64";
    default:
      throw "compiler error: unhandled type";
    }
  } else if (ttype->is_typedef()) {
    t_typedef* ttypedef = (t_typedef*)ttype;
    return zig_namespace(ttype) + zig_type_name(ttypedef);
  } else if (ttype->is_enum()) {
    return zig_namespace(ttype) + zig_type_name(ttype);
  } else if (ttype->is_struct() || ttype->is_xception()) {
    return zig_namespace(ttype) + zig_type_name(ttype);
  } else if (ttype->is_map()) {
    t_map* tmap = (t_map*)ttype;
    return "thrift.Map(" + to_zig_type(tmap->get_key_type()) + ", " + to_zig_type(tmap->get_val_type()) + ")";
  } else if (ttype->is_set()) {
    t_set* tset = (t_set*)ttype;
    return "thrift.Set(" + to_zig_type(tset->get_elem_type()) + ")";
  } else if (ttype->is_list()) {
    t_list* tlist = (t_list*)ttype;
    return "thrift.List(" + to_zig_type(tlist->get_elem_type()) + ")";
  }

  throw "cannot find zig type for " + ttype->get_name();
}

string t_zig_generator::to_zig_field_type_enum(t_type* ttype) {
  ttype = get_true_type(ttype);
  if (ttype->is_base_type()) {
    t_base_type::t_base tbase = ((t_base_type*)ttype)->get_base();
    switch (tbase) {
    case t_base_type::TYPE_VOID:
      throw "will not generate protocol::TType for TYPE_VOID";
    case t_base_type::TYPE_STRING: // both strings and binary are actually encoded as TType::String
      return "thrift.protocol.TType.String";
    case t_base_type::TYPE_UUID:
      return "thrift.protocol.TType.Uuid";
    case t_base_type::TYPE_BOOL:
      return "thrift.protocol.TType.Bool";
    case t_base_type::TYPE_I8:
      return "thrift.protocol.TType.I8";
    case t_base_type::TYPE_I16:
      return "thrift.protocol.TType.I16";
    case t_base_type::TYPE_I32:
      return "thrift.protocol.TType.I32";
    case t_base_type::TYPE_I64:
      return "thrift.protocol.TType.I64";
    case t_base_type::TYPE_DOUBLE:
      return "thrift.protocol.TType.Double";
    default:
      throw "compiler error: unhandled type";
    }
  } else if (ttype->is_enum()) {
    return "thrift.protocol.TType.I32";
  } else if (ttype->is_struct() || ttype->is_xception()) {
    return "thrift.protocol.TType.Struct";
  } else if (ttype->is_map()) {
    return "thrift.protocol.TType.Map";
  } else if (ttype->is_set()) {
    return "thrift.protocol.TType.Set";
  } else if (ttype->is_list()) {
    return "thrift.protocol.TType.List";
  }

  throw "cannot find TType for " + ttype->get_name();
}

bool t_zig_generator::can_generate_simple_const(t_type* ttype) {
  t_type* actual_type = get_true_type(ttype);
  if (actual_type->is_enum()) {
    return true;
  }
  if (actual_type->is_base_type()) {
    t_base_type* tbase_type = (t_base_type*)actual_type;
    switch (tbase_type->get_base()) {
    case t_base_type::TYPE_BOOL:
    case t_base_type::TYPE_I8:
    case t_base_type::TYPE_I16:
    case t_base_type::TYPE_I32:
    case t_base_type::TYPE_I64:
    case t_base_type::TYPE_DOUBLE:
    case t_base_type::TYPE_UUID:
      return true;
    case t_base_type::TYPE_STRING:
      return false;
    default:
      return false;
    }
  }
  return false;
}

bool t_zig_generator::can_generate_const_holder(t_type* ttype) {
  t_type* actual_type = get_true_type(ttype);
  return !can_generate_simple_const(actual_type) && !actual_type->is_service();
}

bool t_zig_generator::is_void(t_type* ttype) {
  return ttype->is_base_type() && ((t_base_type*)ttype)->get_base() == t_base_type::TYPE_VOID;
}

bool t_zig_generator::is_optional_when_reading_from_proto(t_field::e_req req) {
  return req == t_field::T_OPTIONAL || req == t_field::T_OPT_IN_REQ_OUT;
}

t_field::e_req t_zig_generator::actual_field_req(t_field* tfield,
                                                 t_zig_generator::e_struct_type struct_type) {
  return struct_type == t_zig_generator::T_ARGS ? t_field::T_REQUIRED : field_req(tfield);
}

bool t_zig_generator::has_args(t_function* tfunc) {
  return tfunc->get_arglist() != nullptr && !tfunc->get_arglist()->get_sorted_members().empty();
}

bool t_zig_generator::has_non_void_args(t_function* tfunc) {
  bool has_non_void_args = false;

  const vector<t_field*> args = tfunc->get_arglist()->get_sorted_members();
  vector<t_field*>::const_iterator args_iter;
  for (args_iter = args.begin(); args_iter != args.end(); ++args_iter) {
    t_field* tfield = (*args_iter);
    if (!tfield->get_type()->is_void()) {
      has_non_void_args = true;
      break;
    }
  }

  return has_non_void_args;
}

string t_zig_generator::visibility_qualifier(t_zig_generator::e_struct_type struct_type) {
  switch (struct_type) {
  case t_zig_generator::T_ARGS:
  case t_zig_generator::T_RESULT:
    return "";
  default:
    return "pub ";
  }
}

string t_zig_generator::zig_namespace(t_service* tservice) {
  if (zig_file_name(tservice->get_program()) != zig_file_name(get_program())) {
    return zig_module_name(tservice->get_program()) + ".";
  } else {
    return "";
  }
}

string t_zig_generator::zig_namespace(t_type* ttype) {
  if (zig_file_name(ttype->get_program()) != zig_file_name(get_program())) {
    return zig_module_name(ttype->get_program()) + ".";
  } else {
    return "";
  }
}

const t_zig_generator::program_names& t_zig_generator::names_of(const t_program* program) {
  const auto existing = program_names_.find(program);
  if (existing != program_names_.end()) {
    return existing->second;
  }

  program_names& names = program_names_[program];
  set<string>& taken = names.taken;
  taken.insert(std::begin(ZIG_DECLARATION_NAMES), std::end(ZIG_DECLARATION_NAMES));

  // Take `prefix` plus each of the suffixes, with underscores after the prefix if one is taken.
  const auto claim_prefix = [&taken](string prefix, const string& before,
                                     const vector<string>& suffixes) {
    const auto is_taken = [&](const string& suffix) {
      return taken.count(prefix + suffix) || taken.count(before + prefix + suffix);
    };
    while (std::any_of(suffixes.begin(), suffixes.end(), is_taken)) {
      prefix += "_";
    }
    for (const string& suffix : suffixes) {
      taken.insert(prefix + suffix);
      taken.insert(before + prefix + suffix);
    }
    return prefix;
  };

  // The names derived from services come first: users of a service need them to be predictable.
  for (const t_service* tservice : program->get_services()) {
    names.services[tservice] = claim_prefix(zig_camel_case(tservice->get_name()), "T",
                                            {"Client", "Handler", "Processor"});
  }
  for (const t_service* tservice : program->get_services()) {
    for (const t_function* tfunc : tservice->get_functions()) {
      names.functions[tfunc] = claim_prefix(
          zig_camel_case(tservice->get_name()) + zig_camel_case(tfunc->get_name()), "",
          {"Args", RESULT_STRUCT_SUFFIX, RESULT_STRUCT_SUFFIX + "Error",
           CLIENT_RESULT_STRUCT_SUFFIX, CLIENT_RESULT_STRUCT_SUFFIX + "Error"});
    }
  }

  vector<string> type_names;
  for (const t_struct* tstruct : program->get_objects()) {
    type_names.push_back(tstruct->get_name());
  }
  for (const t_enum* tenum : program->get_enums()) {
    type_names.push_back(tenum->get_name());
  }
  for (const t_typedef* ttypedef : program->get_typedefs()) {
    type_names.push_back(ttypedef->get_symbolic());
  }
  names.types = claim_names(type_names, taken);

  for (const t_const* tconst : program->get_consts()) {
    names.consts[tconst] = claim_name(tconst->get_name(), taken);
  }
  return names;
}

// File names can contain characters that identifiers cannot, such as in `my-types.thrift`.
string t_zig_generator::zig_module_identifier(const string& file_name) {
  string identifier = file_name;
  for (char& c : identifier) {
    if (!std::isalnum(static_cast<unsigned char>(c)) && c != '_') {
      c = '_';
    }
  }
  if (std::isdigit(static_cast<unsigned char>(identifier[0]))) {
    identifier = "_" + identifier;
  }
  return identifier;
}

void t_zig_generator::assign_file_names(const set<const t_program*>& modules) {
  set<string> taken = names_of(get_program()).taken;

  set<string> modules_by_name;
  for (const t_program* module : modules) {
    modules_by_name.insert(zig_file_name(module));
  }
  for (const string& module : modules_by_name) {
    module_names_[module] = claim_name(zig_module_identifier(module), taken);
  }

  vector<string> methods;
  for (t_service* tservice : get_program()->get_services()) {
    for (const auto& entry : collect_service_functions(tservice)) {
      methods.push_back(entry.second->get_name());
    }
  }
  method_names_ = claim_names(methods, taken);

  parameter_taken_names_ = taken;
}

string t_zig_generator::zig_type_name(t_type* ttype) {
  const string name = ttype->is_typedef() ? ((t_typedef*)ttype)->get_symbolic() : ttype->get_name();
  return names_of(ttype->get_program()).types.at(name);
}

string t_zig_generator::zig_module_name(const t_program* program) {
  const string file_name = zig_file_name(program);
  const auto module = module_names_.find(file_name);
  return module == module_names_.end() ? zig_module_identifier(file_name) : module->second;
}

string t_zig_generator::zig_field_name(t_field* tfield) {
  return escape_member_name(tfield->get_name(), false);
}

string t_zig_generator::zig_union_field_name(t_field* tfield) {
  return zig_field_name(tfield);
}

vector<string> t_zig_generator::zig_parameter_names(t_struct* arglist) {
  vector<string> names;
  for (const t_field* tfield : arglist->get_sorted_members()) {
    names.push_back(tfield->get_name());
  }
  set<string> taken(parameter_taken_names_);
  const std::map<string, string> claimed = claim_names(names, taken);
  for (string& name : names) {
    name = claimed.at(name);
  }
  return names;
}

string t_zig_generator::zig_safe_name(const string& name) {
  // A second name for a value is a declaration inside the enum, where it would clash with what the
  // functions of the enum use. Escape first names as well, so that the result only depends on `name`.
  const string stem = name.substr(0, name.find_last_not_of('_') + 1);
  if (stem == "self" || stem == "std" || stem == "thrift") {
    return name + "_";
  }
  return escape_member_name(name, true);
}

string t_zig_generator::service_call_client_function_name(t_function* tfunc) {
  return method_names_.at(tfunc->get_name());
}

string t_zig_generator::service_call_handler_function_name(t_function* tfunc) {
  return method_names_.at(tfunc->get_name());
}

string t_zig_generator::client_call_result_struct_name(t_service* tservice, t_function* tfunc) {
  return zig_namespace(tservice) + names_of(tservice->get_program()).functions.at(tfunc)
         + CLIENT_RESULT_STRUCT_SUFFIX;
}

string t_zig_generator::service_call_args_struct_name(t_service* tservice, t_function* tfunc) {
  return zig_namespace(tservice) + names_of(tservice->get_program()).functions.at(tfunc) + "Args";
}

string t_zig_generator::service_call_result_struct_name(t_service* tservice, t_function* tfunc) {
  return zig_namespace(tservice) + names_of(tservice->get_program()).functions.at(tfunc)
         + RESULT_STRUCT_SUFFIX;
}

string t_zig_generator::zig_sync_client_trait_name(t_service* tservice) {
  return "T" + names_of(tservice->get_program()).services.at(tservice) + "Client";
}

string t_zig_generator::zig_sync_handler_interface_name(t_service* tservice) {
  return names_of(tservice->get_program()).services.at(tservice) + "Handler";
}

string t_zig_generator::zig_sync_processor_name(t_service* tservice) {
  return names_of(tservice->get_program()).services.at(tservice) + "Processor";
}

string t_zig_generator::zig_camel_case(const string& name) {
  string str(capitalize(camelcase(name)));
  string_replace(str, "_", "");
  return str;
}

string t_zig_generator::zig_safe_field_id(int32_t id) {
  string id_str = std::to_string(abs(id));
  if (id >= 0) {
    return id_str;
  } else {
    string str("-");
    str += id_str;
    return str;
  }
}

void t_zig_generator::string_replace(string& target,
                                     const string& search_string,
                                     const string& replace_string) {
  if (target.empty()) {
    return;
  }

  size_t match_len = search_string.length();
  size_t replace_len = replace_string.length();

  size_t search_idx = 0;
  size_t match_idx;
  while ((match_idx = target.find(search_string, search_idx)) != string::npos) {
    target.replace(match_idx, match_len, replace_string);
    search_idx = match_idx + replace_len;
  }
}

std::string t_zig_generator::display_name() const {
  return "Zig";
}

THRIFT_REGISTER_GENERATOR(zig, "Zig", "\n")
