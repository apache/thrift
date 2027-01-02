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

#include <string>
#include <fstream>
#include <iostream>
#include <vector>
#include <set>
#include <algorithm>
#include <cctype>
#include <cstdint>
#include <iomanip>
#include <limits>

#include <stdlib.h>
#include <sys/stat.h>
#include <sstream>
#include "thrift/platform.h"
#include "thrift/generate/t_oop_generator.h"

using std::map;
using std::ostream;
using std::ostringstream;
using std::set;
using std::string;
using std::stringstream;
using std::vector;

/**
 * Swift 3 code generator.
 *
 * Designed from the Swift/Cocoa code generator(s)
 */
class t_swift_generator : public t_oop_generator {
public:
  t_swift_generator(t_program* program,
                    const map<string, string>& parsed_options,
                    const string& option_string)
    : t_oop_generator(program) {
    update_keywords_for_validation();

    (void)option_string;
    map<string, string>::const_iterator iter;

    log_unexpected_ = false;
    async_clients_ = false;
    debug_descriptions_ = false;
    no_strict_ = false;
    namespaced_ = false;
    gen_cocoa_ = false;
    promise_kit_ = false;
    safe_enums_ = false;

    for( iter = parsed_options.begin(); iter != parsed_options.end(); ++iter) {
      if( iter->first.compare("log_unexpected") == 0) {
        log_unexpected_ = true;
      } else if( iter->first.compare("async_clients") == 0) {
        async_clients_ = true;
      } else if( iter->first.compare("no_strict") == 0) {
        no_strict_ = true;
      } else if( iter->first.compare("debug_descriptions") == 0) {
        debug_descriptions_ = true;
      } else if( iter->first.compare("namespaced") == 0) {
        namespaced_ = true;
      } else if( iter->first.compare("cocoa") == 0) {
        gen_cocoa_ = true;
      } else if( iter->first.compare("safe_enums") == 0) {
        safe_enums_ = true;
      } else if( iter->first.compare("promise_kit") == 0) {
        if (gen_cocoa_ == false) {
          throw "PromiseKit only available with Swift 2.x, use `cocoa` option" + iter->first;
        }
        promise_kit_ = true;
      } else {
        throw "unknown option swift:" + iter->first;
      }
    }

    out_dir_base_ = "gen-swift";

    // Swift source must not contain any other control characters
    for (char c = 1; c < 0x20; ++c) {
      if (escape_.find(c) == escape_.end()) {
        ostringstream escaped;
        escaped << "\\u{" << std::hex << static_cast<int>(c) << "}";
        escape_[c] = escaped.str();
      }
    }
    escape_['\x7f'] = "\\u{7f}";
  }

  /**
   * Init and close methods
   */

  void init_generator() override;
  void close_generator() override;
  std::string display_name() const override;

  void generate_consts(vector<t_const*> consts) override;

  /**
   * Program-level generation functions
   */

  void generate_typedef(t_typedef* ttypedef) override;
  void generate_enum(t_enum* tenum) override;
  void generate_struct(t_struct* tstruct) override;
  void generate_xception(t_struct* txception) override;
  void generate_service(t_service* tservice) override;

  void render_const_value(ostream& out,
                          t_type* type,
                          t_const_value* value,
                          t_struct* scope = nullptr);

  void generate_swift_struct(ostream& out,
                             t_struct* tstruct,
                             bool is_private);

  void generate_swift_struct_init(ostream& out,
                                  t_struct* tstruct,
                                  bool all,
                                  bool is_private);

  void generate_swift_struct_implementation(ostream& out,
                                            t_struct* tstruct,
                                            bool is_result,
                                            bool is_private);
  void generate_swift_struct_hashable_extension(ostream& out,
                                                t_struct* tstruct,
                                                bool is_private);
  void generate_swift_struct_equatable_extension(ostream& out,
                                                 t_struct* tstruct,
                                                 bool is_private);
  void generate_swift_struct_thrift_extension(ostream& out,
                                              t_struct* tstruct,
                                              bool is_result,
                                              bool is_private);
  void generate_swift_struct_reader(ostream& out, t_struct* tstruct, bool is_private);
  void generate_swift_struct_writer(ostream& out, t_struct* tstruct, bool is_private);
  void generate_swift_struct_default(ostream& out, t_struct* tstruct);

  void generate_swift_struct_printable_extension(ostream& out, t_struct* tstruct);
  void generate_swift_union_reader(ostream& out, t_struct* tstruct);

  string function_result_helper_struct_type(t_service *tservice, t_function* tfunction);
  string function_args_helper_struct_type(t_service* tservice, t_function* tfunction);
  void generate_function_helpers(t_service *tservice, t_function* tfunction);

  /**
   * Service-level generation functions
   */

  void generate_swift_service_protocol(ostream& out, t_service* tservice);
  void generate_swift_service_protocol_async(ostream& out, t_service* tservice);

  void generate_swift_service_client(ostream& out, t_service* tservice);
  void generate_swift_service_client_async(ostream& out, t_service* tservice);

  void generate_swift_service_client_send_function_implementation(ostream& out,
                                                                  t_service* tservice,
                                                                  t_function* tfunction,
                                                                  bool needs_protocol);
  void generate_swift_service_client_send_function_invocation(ostream& out, t_function* tfunction);
  void generate_swift_service_client_send_async_function_invocation(ostream& out,
                                                                    t_function* tfunction);
  void generate_swift_service_client_recv_function_implementation(ostream& out,
                                                                  t_service* tservice,
                                                                  t_function* tfunction,
                                                                  bool needs_protocol);
  void generate_swift_service_client_implementation(ostream& out, t_service* tservice);
  void generate_swift_service_client_async_implementation(ostream& out, t_service* tservice);

  void generate_swift_service_server(ostream& out, t_service* tservice);
  void generate_swift_service_server_implementation(ostream& out, t_service* tservice);
  void generate_swift_service_helpers(t_service* tservice);

  /**
   * Helper rendering functions
   */

  string swift_imports();
  string swift_thrift_imports();
  string type_name(t_type* ttype, bool is_optional=false, bool is_forced=false);
  string qualified_name(const t_type* ttype, const string& name);
  string base_type_name(t_base_type* tbase);
  string declare_property(t_field* tfield, bool is_private, t_struct* tstruct);
  string function_signature(t_function* tfunction);
  string async_function_signature(t_function* tfunction);
  string handler_call(t_function* tfunction);
  string const_name(t_const* tconst);
  int64_t integer_that_fits(t_base_type::t_base type, int64_t value);
  string double_literal(double value);
  string binary_literal(const string& value);
  void generate_undeclared_error_clause(ostream& out, t_function* tfunction);

  string argument_list(t_struct* tstruct, string protocol_name, bool is_internal);
  string type_to_enum(t_type* ttype, bool qualified=false);
  string maybe_escape_identifier(const string& identifier);
  string member(const string& object, t_field* tfield);
  string argument_label(t_field* tfield);
  string parameter(t_field* tfield, t_struct* tstruct, bool in_client = false);
  string parameter_value(t_field* tfield, t_struct* tstruct, bool in_client = false);
  void populate_reserved_words();
  /** Swift 3 specific */
  string enum_case_name(t_enum* tenum, t_enum_value* tenum_case);
  void function_docstring(ostream& out, t_function* tfunction);
  void async_function_docstring(ostream& out, t_function* tfunction);
  void generate_docstring(ostream& out, string& doc);
  void generate_parameters_docstring(ostream& out, t_struct* arglist);

  /** Swift 2/Cocoa carryover */
  string promise_function_signature(t_function* tfunction);
  string function_name(t_function* tfunction);
  void generate_old_swift_struct_writer(ostream& out,t_struct* tstruct, bool is_private);
  void generate_old_swift_struct_result_writer(ostream& out, t_struct* tstruct);

  /** Swift 2/Cocoa backwards compatibility*/
  void generate_old_enum(t_enum* tenum);
  void generate_old_swift_struct(ostream& out,
                                 t_struct* tstruct,
                                 bool is_private);
  void generate_old_swift_service_client_async_implementation(ostream& out,
                                                              t_service* tservice);

  static std::string get_real_swift_module(const t_program* program) {
    std::string real_module = program->get_namespace("swift");
    if (real_module.empty()) {
      return program->get_name();
    }
    return real_module;
  }

  /**
   * The name of the Swift module for a program. Swift Package Manager puts '_' for
   * the characters in the name of a target that an identifier cannot have.
   */
  string module_name(const t_program* program) {
    string name = get_real_swift_module(program);
    for (char& c : name) {
      if (!isalnum(static_cast<unsigned char>(c))) {
        c = '_';
      }
    }
    if (isdigit(static_cast<unsigned char>(name[0]))) {
      name[0] = '_';
    }
    return maybe_escape_identifier(name);
  }

  /** The name of the property for a field. Every Hashable has a hashValue already. */
  string property_name(t_field* tfield) {
    string name = tfield->get_name();
    return name == "hashValue" && !gen_cocoa_ ? "hashValue_" : maybe_escape_identifier(name);
  }

  /** The name of a generic parameter, which would hide a type of the IDL with the same name. */
  string generic_name(string name) {
    while (declared_types_.count(name) != 0) {
      name += "_";
    }
    return name;
  }

  /** Whether the types of a program are in the module that this program is generated for. */
  bool in_same_module(const t_program* program) {
    return !namespaced_ || program == nullptr || module_name(program) == module_name(program_);
  }

  /**
   * Whether Swift takes the name of a module for a type: one that the IDL declares, such as Order
   * in Order.thrift, or a struct of the C library. Then it finds nothing with the module in front.
   */
  bool type_hides_module(const string& module) {
    static const std::set<string> c_structs
        = {"entry", "group", "linger", "option", "passwd", "stat", "timezone", "tm", "user"};
    return declared_types_.count(module) != 0 || c_structs.count(module) != 0;
  }

private:

  void block_open(ostream& out) {
    out << " {" << '\n';
    indent_up();
  }

  void block_close(ostream& out, bool end_line=true) {
    indent_down();
    indent(out) << "}";
    if (end_line) out << '\n';
  }

  bool field_is_optional(t_field* tfield) {
    bool opt = tfield->get_req() == t_field::T_OPTIONAL;
    if (tfield->annotations_.find("swift.nullable") != tfield->annotations_.end() && tfield->get_req() != t_field::T_REQUIRED) {
      opt = true;
    }
    if (recursive_fields_.count(tfield) != 0) {
      opt = true;
    }
    if (gen_cocoa_) { // Backwards compatibility, only if its actually "optional"
      opt = tfield->get_req() == t_field::T_OPTIONAL;
    }
    return opt;
  }

  bool struct_has_required_fields(t_struct* tstruct) {
    const vector<t_field*>& members = tstruct->get_members();
    vector<t_field*>::const_iterator m_iter;
    for (m_iter = members.begin(); m_iter != members.end(); ++m_iter) {
      if (!field_is_optional(*m_iter)) {
        return true;
      }
    }
    return false;
  }

  bool struct_has_optional_fields(t_struct* tstruct) {
    const vector<t_field*>& members = tstruct->get_members();
    vector<t_field*>::const_iterator m_iter;
    for (m_iter = members.begin(); m_iter != members.end(); ++m_iter) {
      if (field_is_optional(*m_iter)) {
        return true;
      }
    }
    return false;
  }

  /**
   * The processor of a service that extends another one uses the handlers of the
   * other processor. With namespaced, that can be one of another module.
   */
  string handlers_visibility() { return namespaced_ && !gen_cocoa_ ? "public " : ""; }

  /**
   * Name of the local variable that holds a field while a struct is being read.
   * The prefix keeps it from shadowing a type, e.g. a field named after its own
   * type ("1: delegate delegate"), the struct itself, a Swift type such as Bool,
   * or the "proto" parameter.
   */
  string reader_local_name(t_field* tfield) { return "__" + tfield->get_name(); }

  /**
   * Inside a struct's own extension its members shadow types of the same name:
   * in "1: delegate delegate", the expression delegate.read(from:) finds the
   * property, not the type. Tells whether any identifier in a type expression
   * is the name of a member of tstruct, or of one that every struct has.
   */
  bool type_shadowed_by_member(const string& type_expr, t_struct* tstruct) {
    std::set<string> members
        = {"description", "fieldIds", "hash", "read", "structName", "thriftType", "write"};
    const vector<t_field*>& fields = tstruct->get_members();
    for (vector<t_field*>::const_iterator f_iter = fields.begin(); f_iter != fields.end();
         ++f_iter) {
      members.insert((*f_iter)->get_name());
    }
    string ident;
    for (size_t i = 0; i <= type_expr.size(); ++i) {
      char c = i < type_expr.size() ? type_expr[i] : ' ';
      if (isalnum((unsigned char)c) || c == '_') {
        ident += c;
      } else {
        if (!ident.empty() && members.count(ident)) {
          return true;
        }
        ident.clear();
      }
    }
    return false;
  }

  /**
   * The default value that the IDL gives a field of a struct, or "" if there is
   * none, or none that Swift can have, such as {} for a union.
   */
  string idl_default_value(t_field* tfield, t_struct* tstruct) {
    if (tfield->get_value() == nullptr) {
      return "";
    }
    try {
      return render_field_value(tfield, tfield->get_value(), tstruct);
    } catch (const string&) {
      return "";
    }
  }

  /** Renders the value of a field. For an optional one, .none alone would be nil. */
  string render_field_value(t_field* tfield, t_const_value* value, t_struct* scope) {
    std::ostringstream out;
    render_const_value(out, tfield->get_type(), value, scope);
    return field_is_optional(tfield) && out.str() == ".`none`" ? ".some(.none)" : out.str();
  }

  /**
   * The value a field takes when the data being read leaves it out, or "" if it
   * has none. A writer can leave out a field that has its default value from the
   * IDL. Without one, a field with default requiredness takes the default value
   * of its type, unless that has none (a union, or a struct that would have to
   * contain itself). Such a field is optional on the wire: other languages,
   * Python for one, do not write it while it is unset.
   */
  string reader_default_value(t_field* tfield, t_struct* tstruct) {
    if (tfield->get_req() == t_field::T_REQUIRED) {
      return "";
    }
    string idl_default = idl_default_value(tfield, tstruct);
    if (!idl_default.empty() || field_is_optional(tfield)) {
      return idl_default;
    }
    try {
      std::ostringstream value;
      render_default_value(value, tfield->get_type());
      return value.str();
    } catch (const string&) {
      return "";
    }
  }

  void find_declared_types(t_program* program, std::set<t_program*>& visited);

  /**
   * A name of the Swift library or of Foundation, with its module if the IDL
   * declares a type with that name.
   */
  string library_name(const string& name) {
    if (declared_types_.count(name) == 0) {
      return name;
    }
    return (name == "Data" || name == "UUID" ? "Foundation." : "Swift.") + name;
  }

  void find_recursive_fields(t_program* program,
                             std::set<t_program*>& visited,
                             std::set<t_field*>& found);
  bool struct_requires(t_type* ttype, t_struct* target, std::set<t_struct*>& visited);

  bool union_is_recursive(t_struct* tunion);
  bool union_reaches(t_type* ttype, t_struct* target, std::set<t_struct*>& visited);
  void render_default_value(ostream& out, t_type* type);
  bool has_default_value(t_struct* tstruct);

  /**
   * The name of a type for a value of it, or "" if Swift has to find the type from
   * the context: because a member of the struct around the value has that name, or
   * because the type is from a module that only an included file imports.
   */
  string value_type_name(t_type* type, t_struct* scope) {
    string name = type_name(type);
    if (scope != nullptr && type_shadowed_by_member(name, scope)) {
      return "";
    }
    const t_program* program = type->get_program();
    const vector<t_program*>& imported = program_->get_includes();
    if (!in_same_module(program)
        && std::none_of(imported.begin(), imported.end(), [this, program](t_program* include) {
             return module_name(include) == module_name(program);
           })) {
      return "";
    }
    return name;
  }

  /** Whether Swift finds a member of a union only without the name of the union in front. */
  bool needs_implicit_type(t_field* member) {
    const string& name = member->get_name();
    return name == "Type" || name == "Protocol" || name == "init";
  }

  /** Whether a member of a union is a union whose type name the member itself hides. */
  bool hides_union_type(t_field* member, t_struct* tunion) {
    t_type* type = get_true_type(member->get_type());
    return type->is_struct() && ((t_struct*)type)->is_union()
           && type_shadowed_by_member(type_name(member->get_type()), tunion);
  }

  /** Another name for the type of a member, for use inside of the union's extension. */
  string hidden_type_alias(t_field* member, t_struct* tunion) {
    return tunion->get_name() + "_" + member->get_name() + "_type";
  }

  string constants_declarations_;

  /** The names of the types in this program and the ones it includes. */
  std::set<string> declared_types_;
  /** The ones in the same Swift module. */
  std::set<string> module_types_;

  /** Fields with default requiredness that are optional in Swift, see find_recursive_fields(). */
  std::set<t_field*> recursive_fields_;
  /** What has_default_value() has found out. */
  std::map<t_struct*, bool> default_values_;

  /**
   * File streams
   */

  ofstream_with_content_based_conditional_update f_decl_;
  ofstream_with_content_based_conditional_update f_impl_;

  bool log_unexpected_;
  bool async_clients_;

  bool debug_descriptions_;
  bool no_strict_;
  bool namespaced_;
  bool safe_enums_;
  set<string> swift_reserved_words_;

  /** Swift 2/Cocoa compatibility */
  bool gen_cocoa_;
  bool promise_kit_;

protected:
  std::set<std::string> lang_keywords_for_validation() const override {
      return {};
  }
};

/**
 * Prepares for file generation by opening up the necessary file output
 * streams.
 */
void t_swift_generator::init_generator() {
  // Make output directory
  string module = get_real_swift_module(program_);
  string out_dir = get_out_dir();
  string module_path = out_dir;
  if (namespaced_ && !module.empty()) {
    module_path = module_path + "/" + module;
  }
  MKDIR(module_path.c_str());

  populate_reserved_words();
  std::set<t_program*> visited;
  find_declared_types(program_, visited);
  visited.clear();
  std::set<t_field*> recursive_fields;
  find_recursive_fields(program_, visited, recursive_fields);
  recursive_fields_ = recursive_fields;

  // we have a .swift declarations file...
  string f_decl_name = program_name_ + ".swift";
  string f_decl_fullname = module_path + "/" + f_decl_name;
  f_decl_.open(f_decl_fullname.c_str());

  f_decl_ << autogen_comment() << '\n';

  f_decl_ << swift_imports() << swift_thrift_imports() << '\n';

  // ...and a .swift implementation extensions file
  string f_impl_name = program_name_ + "+Exts.swift";
  string f_impl_fullname = module_path + "/" + f_impl_name;
  f_impl_.open(f_impl_fullname.c_str());

  f_impl_ << autogen_comment() << '\n';

  f_impl_ << swift_imports() << swift_thrift_imports() << '\n';

}

/**
 * Prints standard Cocoa imports
 *
 * @return List of imports for Cocoa libraries
 */
string t_swift_generator::swift_imports() {

  vector<string> includes_list;
  includes_list.emplace_back("Foundation");

  ostringstream includes;

  vector<string>::const_iterator i_iter;
  for (i_iter=includes_list.begin(); i_iter!=includes_list.end(); ++i_iter) {
    includes << "import " << *i_iter << '\n';
  }

  if (namespaced_) {
    std::set<string> modules;
    for (t_program* program_include : program_->get_includes()) {
      if (!in_same_module(program_include) && modules.insert(module_name(program_include)).second) {
        includes << "import " << module_name(program_include) << '\n';
      }
    }
  }
  includes << '\n';

  return includes.str();
}

/**
 * Prints Thrift runtime imports
 *
 * @return List of imports necessary for Thrift runtime
 */
string t_swift_generator::swift_thrift_imports() {

  vector<string> includes_list;
  includes_list.emplace_back("Thrift");

  if (gen_cocoa_ && promise_kit_) {
    includes_list.emplace_back("PromiseKit");
  }

  ostringstream includes;

  vector<string>::const_iterator i_iter;
  for (i_iter=includes_list.begin(); i_iter!=includes_list.end(); ++i_iter) {
    includes << "import " << *i_iter << '\n';
  }

  includes << '\n';

  return includes.str();
}

/**
 * Finish up generation.
 */
void t_swift_generator::close_generator() {
  // stick our constants declarations at the end of the header file
  // since they refer to things we are defining.
  f_decl_ << constants_declarations_ << '\n';
}

/**
 * Generates a typedef. This is just a simple 1-liner in Swift
 *
 * @param ttypedef The type definition
 */
void t_swift_generator::generate_typedef(t_typedef* ttypedef) {
  if (type_name(ttypedef) == type_name(ttypedef->get_type())) {
    return; // the type of an included file, which is in the same module
  }
  f_decl_ << indent() << "public typealias " << maybe_escape_identifier(ttypedef->get_symbolic())
          << " = " << type_name(ttypedef->get_type()) << '\n';
  f_decl_ << '\n';
}

/**
 * Generates code for an enumerated type. In Swift, this is
 * essentially the same as the thrift definition itself, using
 * Swift syntax.  Conforms to TEnum which
 * implements read/write.
 *
 * @param tenum The enumeration
 */
void t_swift_generator::generate_enum(t_enum* tenum) {
  if (gen_cocoa_) {
    generate_old_enum(tenum);
    return;
  }
  string name = type_name(tenum);
  f_decl_ << indent() << "public enum " << name << " : TEnum";
  block_open(f_decl_);

  // Two cases would not be equal. So only the first name of a number is a case.
  vector<t_enum_value*> constants;
  string other_names;
  vector<t_enum_value*>::iterator c_iter;
  string unknown_case = "unknown";
  for (t_enum_value* constant : tenum->get_constants()) {
    string case_name = enum_case_name(tenum, constant);
    c_iter = std::find_if(constants.begin(), constants.end(), [constant](t_enum_value* other) {
      return other->get_value() == constant->get_value();
    });
    if (c_iter == constants.end()) {
      constants.push_back(constant);
    } else {
      other_names += indent() + "public static var " + case_name + ": " + name + " { return ."
                     + enum_case_name(tenum, *c_iter) + " }\n";
    }
    if (case_name == unknown_case) {
      unknown_case = "unknownValue"; // no other name has a capital letter
    }
  }
  // An enum without values has it too: no code could use a Swift enum without cases.
  bool has_unknown_case = safe_enums_ || constants.empty();

  for (c_iter = constants.begin(); c_iter != constants.end(); ++c_iter) {
    f_decl_ << indent() << "case " << enum_case_name(tenum, *c_iter) << '\n';
  }

  // unknown associated value case for safety and similar behavior to other languages
  if (has_unknown_case) {
    f_decl_ << indent() << "case " << unknown_case << "(" << library_name("Int32") << ")" << '\n';
  }
  f_decl_ << other_names << '\n';

  // TSerializable read(from:)
  f_decl_ << indent() << "public static func read(from proto: TProtocol) throws -> " << name;
  block_open(f_decl_);
  f_decl_ << indent() << "let raw: " << library_name("Int32") << " = try proto.read()" << '\n';
  f_decl_ << indent() << "let new = " << name << "(rawValue: raw)" << '\n';

  f_decl_ << indent() << "if let unwrapped = new {" << '\n';
  indent_up();
  f_decl_ << indent() << "return unwrapped" << '\n';
  indent_down();
  f_decl_ << indent() << "} else {" << '\n';
  indent_up();
  f_decl_ << indent() << "throw TProtocolError(error: .invalidData," << '\n';
  f_decl_ << indent() << "                     message: \"Invalid enum value (\\(raw)) for \\("
          << name << ".self)\")" << '\n';
  indent_down();
  f_decl_ << indent() << "}" << '\n';
  block_close(f_decl_);

  // empty init for TSerializable
  f_decl_ << '\n';
  f_decl_ << indent() << "public init()";
  block_open(f_decl_);

  f_decl_ << indent() << "self = ."
          << (constants.empty() ? "unknown(0)" : enum_case_name(tenum, constants.front())) << '\n';
  block_close(f_decl_);
  f_decl_ << '\n';

  // rawValue getter
  f_decl_ << indent() << "public var rawValue: " << library_name("Int32");
  block_open(f_decl_);
  f_decl_ << indent() << "switch self {" << '\n';
  for (c_iter = constants.begin(); c_iter != constants.end(); ++c_iter) {
    f_decl_ << indent() << "case ." << enum_case_name(tenum, *c_iter) << ": return "
            << (*c_iter)->get_value() << '\n';
  }
  if (has_unknown_case) {
    f_decl_ << indent() << "case ." << unknown_case << "(let value): return value" << '\n';
  }
  f_decl_ << indent() << "}" << '\n';
  block_close(f_decl_);
  f_decl_ << '\n';

  // convenience rawValue initializer
  f_decl_ << indent() << "public init?(rawValue: " << library_name("Int32") << ")";
  block_open(f_decl_);
  f_decl_ << indent() << "switch rawValue {" << '\n';;
  for (c_iter = constants.begin(); c_iter != constants.end(); ++c_iter) {
    f_decl_ << indent() << "case " << (*c_iter)->get_value() << ": self = ."
            << enum_case_name(tenum, *c_iter) << '\n';
  }
  if (!has_unknown_case) {
    f_decl_ << indent() << "default: return nil" << '\n';
  } else {
    f_decl_ << indent() << "default: self = ." << unknown_case << "(rawValue)" << '\n';
  }
  f_decl_ << indent() << "}" << '\n';
  block_close(f_decl_);




  block_close(f_decl_);
  f_decl_ << '\n';
}

/**
 * Generates code for an enumerated type. This is for Swift 2.x/Cocoa
 * backwards compatibility
 *
 * @param tenum The enumeration
 */
void t_swift_generator::generate_old_enum(t_enum* tenum) {
  if (tenum->get_constants().empty()) {
    throw "swift:cocoa has no enum without values: " + tenum->get_name();
  }
  f_decl_ << indent() << "public enum " << tenum->get_name() << " : Int32";
  block_open(f_decl_);

  vector<t_enum_value*> constants = tenum->get_constants();
  vector<t_enum_value*>::iterator c_iter;

  for (c_iter = constants.begin(); c_iter != constants.end(); ++c_iter) {
    f_decl_ << indent() << "case " << (*c_iter)->get_name()
            << " = " << (*c_iter)->get_value() << '\n';
  }

  f_decl_ << '\n';
  f_decl_ << indent() << "public init() { self.init(rawValue: " << constants.front()->get_value() << ")! }" << '\n';

  block_close(f_decl_);
  f_decl_ << '\n';

  f_impl_ << indent() << "extension " << tenum->get_name() << " : TEnum";
  block_open(f_impl_);

  f_impl_ << '\n';

  f_impl_ << indent() << "public static func readValueFromProtocol(proto: TProtocol) throws -> " << tenum->get_name();
  block_open(f_impl_);
  f_impl_ << indent() << "var raw = Int32()" << '\n'
          << indent() << "try proto.readI32(&raw)" << '\n'
          << indent() << "return " << tenum->get_name() << "(rawValue: raw)!" << '\n';
  block_close(f_impl_);
  f_impl_ << '\n';

  f_impl_ << indent() << "public static func writeValue(value: " << tenum->get_name() << ", toProtocol proto: TProtocol) throws";
  block_open(f_impl_);
  f_impl_ << indent() << "try proto.writeI32(value.rawValue)" << '\n';
  block_close(f_impl_);
  f_impl_ << '\n';

  block_close(f_impl_);
  f_impl_ << '\n';
}

string t_swift_generator::enum_case_name(t_enum* tenum, t_enum_value* tenum_case) {
  // force to lowercase for Swift style, maybe escape if its a keyword
  string name = lowercase(tenum_case->get_name());
  for (t_enum_value* other : tenum->get_constants()) {
    if (other != tenum_case && lowercase(other->get_name()) == name) {
      name = tenum_case->get_name(); // the names differ in case only
      break;
    }
  }
  return maybe_escape_identifier(name);
}

/**
 * The name of a constant: with a capital letter, or as in the IDL if a type or
 * another constant has that name.
 */
string t_swift_generator::const_name(t_const* tconst) {
  // The types that generated code uses
  static const std::set<string> library_types = {"Bool",
                                                 "Data",
                                                 "Double",
                                                 "Error",
                                                 "Foundation",
                                                 "Hashable",
                                                 "Hasher",
                                                 "Int16",
                                                 "Int32",
                                                 "Int64",
                                                 "Int8",
                                                 "String",
                                                 "Swift",
                                                 "Thrift",
                                                 "UUID",
                                                 "Void"};
  std::set<string> types = module_types_;
  types.insert(library_types.begin(), library_types.end());

  string name = capitalize(tconst->get_name());
  bool taken = types.count(name) != 0;
  for (t_const* other : program_->get_consts()) {
    taken = taken || (other != tconst && capitalize(other->get_name()) == name);
  }
  if (taken) {
    name = tconst->get_name();
  }
  while (types.count(name) != 0) {
    name += "_";
  }
  return maybe_escape_identifier(name);
}

/**
 * Generates public constants for all Thrift constants.
 *
 * @param consts Constants to generate
 */
void t_swift_generator::generate_consts(vector<t_const*> consts) {

  ostringstream const_interface;

  // Public constants for base types & strings
  vector<t_const*>::iterator c_iter;
  for (c_iter = consts.begin(); c_iter != consts.end(); ++c_iter) {
    t_type* type = (*c_iter)->get_type();
    ostringstream value;
    try {
      render_const_value(value, type, (*c_iter)->get_value());
    } catch (const string& error) {
      // Other languages have such a value, a struct without a required field for example.
      pwarning(1,
               "Swift does not get the constant %s. %s\n",
               (*c_iter)->get_name().c_str(),
               error.c_str());
      const_interface << "// Without the constant " << (*c_iter)->get_name() << ". " << error
                      << '\n'
                      << '\n';
      continue;
    }
    const_interface << "public let " << const_name(*c_iter) << " : " << type_name(type) << " = "
                    << value.str() << '\n'
                    << '\n';
  }

  // this gets spit into the header file in ::close_generator
  constants_declarations_ = const_interface.str();

}

/**
 * Generates a struct definition for a thrift data type. This is a struct
 * with public members. Optional types are used for optional properties to
 * allow them to be tested for availability. Separate inits are included for
 * required properties & all properties.
 *
 * Generates extensions to provide conformance to TStruct, TSerializable,
 * Hashable & Equatable
 *
 * @param tstruct The struct definition
 */
void t_swift_generator::generate_struct(t_struct* tstruct) {
  generate_swift_struct(f_decl_, tstruct, false);
  generate_swift_struct_implementation(f_impl_, tstruct, false, false);
}

/**
 * Exceptions are structs, but they conform to Error
 *
 * @param tstruct The struct definition
 */
void t_swift_generator::generate_xception(t_struct* txception) {
  generate_swift_struct(f_decl_, txception, false);
  generate_swift_struct_implementation(f_impl_, txception, false, false);
}

void t_swift_generator::generate_docstring(ostream& out, string& doc) {
  if (doc != "") {
    std::vector<std::string> strings;

    std::string::size_type pos = 0;
    std::string::size_type prev = 0;
    while (((pos = doc.find("\n", prev)) != std::string::npos)
        || ((pos = doc.find("\r", prev)) != std::string::npos)
        || ((pos = doc.find("\r\n", prev)) != std::string::npos))
    {
        strings.push_back(doc.substr(prev, pos - prev));
        prev = pos + 1;
    }

    // To get the last substring (or only, if delimiter is not found)
    strings.push_back(doc.substr(prev));

    vector<string>::const_iterator d_iter;
    for (d_iter = strings.begin(); d_iter != strings.end(); ++d_iter) {
      if ((*d_iter) != "") {
        out << indent() << "/// " << (*d_iter) << '\n';
      }
    }
  }
}



/**
 * Generate the interface for a struct. Only properties and
 * init methods are included.
 *
 * @param tstruct The struct definition
 * @param is_private
 *                Is the struct public or private
 */
void t_swift_generator::generate_swift_struct(ostream& out,
                                              t_struct* tstruct,
                                              bool is_private) {

  if (gen_cocoa_) {
    generate_old_swift_struct(out, tstruct, is_private);
    return;
  }
  string doc = tstruct->get_doc();
  generate_docstring(out, doc);


  // properties
  const vector<t_field*>& members = tstruct->get_members();
  vector<t_field*>::const_iterator m_iter;


  if (tstruct->is_union()) {
    // special, unions
    // A union is a Swift enum, a value type: one that contains itself, directly
    // or through other unions, needs "indirect" to have a finite size.
    out << indent() << "public " << (union_is_recursive(tstruct) ? "indirect " : "") << "enum "
        << type_name(tstruct);
    block_open(out);
    for (m_iter = members.begin(); m_iter != members.end(); ++m_iter) {
      out << '\n';
      string doc = (*m_iter)->get_doc();
      generate_docstring(out, doc);
      out << indent() << "case "
          << maybe_escape_identifier((*m_iter)->get_name()) << "(val: "
          << type_name((*m_iter)->get_type(), false) << ")" << '\n';
    }
  } else {
    // Normal structs

    string visibility = is_private ? (gen_cocoa_ ? "private" : "fileprivate") : "public";

    out << indent() << visibility << " final class " << type_name(tstruct);

    if (tstruct->is_xception()) {
      // Error seems to be a common exception name in thrift
      out << " : " << (declared_types_.count("Swift") == 0 ? "Swift.Error" : "Error");
    }

    block_open(out);
    vector<t_field*> sorted = members;
    sort(sorted.begin(), sorted.end(), [](t_field *a, t_field *b) { return (a->get_key() < b->get_key()); } );
    for (m_iter = sorted.begin(); m_iter != sorted.end(); ++m_iter) {
      out << '\n';
      string doc = (*m_iter)->get_doc();
      generate_docstring(out, doc);

      out << indent() << declare_property(*m_iter, is_private, tstruct) << '\n';
    }

    out << '\n';
    out << '\n';

    if (!struct_has_required_fields(tstruct)) {
      indent(out) << visibility << " init() { }" << '\n';
    }
    if (struct_has_required_fields(tstruct)) {
      generate_swift_struct_init(out, tstruct, false, is_private);
    }
    if (struct_has_optional_fields(tstruct)) {
      generate_swift_struct_init(out, tstruct, true, is_private);
    }
  }

  block_close(out);

  out << '\n';
}

/**
 * Legacy Swift2/Cocoa generator
 *
 * @param tstruct
 * @param is_private
 */


void t_swift_generator::generate_old_swift_struct(ostream& out,
                                                  t_struct* tstruct,
                                                  bool is_private) {
  string visibility = is_private ? "private" : "public";

  out << indent() << visibility << " final class " << tstruct->get_name();

  if (tstruct->is_xception()) {
    out << " : ErrorType";
  }

  block_open(out);

  // properties
  const vector<t_field*>& members = tstruct->get_members();
  vector<t_field*>::const_iterator m_iter;

  for (m_iter = members.begin(); m_iter != members.end(); ++m_iter) {
    out << '\n';
    out << indent() << declare_property(*m_iter, is_private, tstruct) << '\n';
  }

  out << '\n';

  // init

  indent(out) << visibility << " init()";
  block_open(out);
  block_close(out);

  out << '\n';

  if (struct_has_required_fields(tstruct)) {
    generate_swift_struct_init(out, tstruct, false, is_private);
  }
  if (struct_has_optional_fields(tstruct)) {
    generate_swift_struct_init(out, tstruct, true, is_private);
  }

  block_close(out);

  out << '\n';
}

/**
 * Generate struct init for properties
 *
 * @param tstruct The structure definition
 * @param all     Generate init with all or just required properties
 * @param is_private
 *                Is the initializer public or private
 */
void t_swift_generator::generate_swift_struct_init(ostream& out,
                                                   t_struct* tstruct,
                                                   bool all,
                                                   bool is_private) {

  string visibility = is_private ? (gen_cocoa_ ? "private" : "fileprivate") : "public";

  indent(out) << visibility << " init(";

  const vector<t_field*>& members = tstruct->get_members();
  vector<t_field*>::const_iterator m_iter;

  bool first=true;
  for (m_iter = members.begin(); m_iter != members.end();) {
    if (all || !field_is_optional(*m_iter)) {
      if (first) {
        first = false;
      }
      else {
        out << ", ";
      }
      out << (gen_cocoa_ ? (*m_iter)->get_name() : parameter(*m_iter, tstruct)) << ": "
          << type_name((*m_iter)->get_type(), field_is_optional(*m_iter));
      // Only one of the initializers, so that a call always fits one of them.
      if (!all && !is_private && !gen_cocoa_) {
        string default_value = idl_default_value(*m_iter, tstruct);
        out << (default_value.empty() ? "" : " = ") << default_value;
      }
    }
    ++m_iter;
  }
  out << ")";

  block_open(out);

  for (m_iter = members.begin(); m_iter != members.end(); ++m_iter) {
    if (!gen_cocoa_) {
      bool should_set = all;
      should_set = should_set || !field_is_optional((*m_iter));
      if (should_set) {
        out << indent() << "self." << property_name(*m_iter) << " = "
            << parameter_value(*m_iter, tstruct) << '\n';
      }
    } else {
      /** legacy Swift2/Cocoa */
      if (all || (*m_iter)->get_req() == t_field::T_REQUIRED || (*m_iter)->get_req() == t_field::T_OPT_IN_REQ_OUT) {
        out << indent() << "self." << maybe_escape_identifier((*m_iter)->get_name()) << " = "
            << maybe_escape_identifier((*m_iter)->get_name()) << '\n';
      }
    }
  }

  block_close(out);

  out << '\n';
}

/**
 * Generate the hashable protocol implementation
 *
 * @param tstruct The structure definition
 * @param is_private
 *                Is the struct public or private
 */
void t_swift_generator::generate_swift_struct_hashable_extension(ostream& out,
                                                                 t_struct* tstruct,
                                                                 bool is_private) {

  string visibility = is_private ? (gen_cocoa_ ? "private" : "fileprivate") : "public";
  indent(out) << "extension " << type_name(tstruct) << " : " << library_name("Hashable");
  block_open(out);
  out << '\n';
  indent(out) << visibility << " func hash(into hasher: inout " << library_name("Hasher") << ")";
  block_open(out);

  const vector<t_field*>& members = tstruct->get_members();
  vector<t_field*>::const_iterator m_iter;

  if (!members.empty()) {
    if (!tstruct->is_union()) {
      for (m_iter = members.begin(); m_iter != members.end(); ++m_iter) {
        t_field* tfield = *m_iter;
        indent(out) << "hasher.combine(" << member("", tfield) << ")" << '\n';
      }
    } else {
      indent(out) << "switch self {" << '\n';
      for (m_iter = members.begin(); m_iter != members.end(); m_iter++) {
        t_field *tfield = *m_iter;
        indent(out) << "case ." << maybe_escape_identifier(tfield->get_name())
                    << "(let val): hasher.combine(" << tfield->get_key() << "); hasher.combine(val)"
                    << '\n';
      }
      indent(out) << "}" << '\n' << '\n';
    }
  }
  block_close(out);
  out << '\n';
  block_close(out);
  out << '\n';
}

/**
 * Generate the equatable protocol implementation
 *
 * @param tstruct The structure definition
 * @param is_private
 *                Is the struct public or private
 */
void t_swift_generator::generate_swift_struct_equatable_extension(ostream& out,
                                                                  t_struct* tstruct,
                                                                  bool is_private) {

  string visibility = is_private ? (gen_cocoa_ ? "private" : "fileprivate") : "public";

  indent(out) << visibility << " func ==(lhs: " << type_name(tstruct)
              << ", rhs: " << type_name(tstruct) << ") -> " << library_name("Bool");
  block_open(out);
  indent(out) << "return";

  const vector<t_field*>& members = tstruct->get_members();
  vector<t_field*>::const_iterator m_iter;

  if (members.size()) {
    if (!tstruct->is_union()) {
      out << '\n';
      indent_up();

      for (m_iter = members.begin(); m_iter != members.end();) {
        t_field* tfield = *m_iter;
        indent(out) << "(" << member("lhs", tfield) << (gen_cocoa_ ? " ?" : " ")
                    << "== " << member("rhs", tfield) << ")"; // swift 2 ?== operator not in 3?
        if (++m_iter != members.end()) {
          out << " &&";
        }
        out << '\n';
      }
      indent_down();
    } else {
      block_open(out);
      indent(out) << "switch (lhs, rhs) {" << '\n';
      for (m_iter = members.begin(); m_iter != members.end(); ++m_iter) {
        t_field* tfield = *m_iter;
        indent(out) << "case (." << maybe_escape_identifier(tfield->get_name()) << "(let lval), ."
                    << maybe_escape_identifier(tfield->get_name())
                    << "(let rval)): return lval == rval" << '\n';
      }
      indent(out) << "default: return false" << '\n';
      indent(out) << "}" << '\n';
      indent_down();
      indent(out) << "}()" << '\n';
    }
  }
  else {
    out << " true" << '\n';
  }

  block_close(out);
  out << '\n';
}

/**
 * Generate struct implementation. Produces extensions that
 * fulfill the requisite protocols to complete the value.
 *
 * @param tstruct The struct definition
 * @param is_result
 *                If this is a result it needs a different writer
 * @param is_private
 *                Is the struct public or private
 */
void t_swift_generator::generate_swift_struct_implementation(ostream& out,
                                                             t_struct* tstruct,
                                                             bool is_result,
                                                             bool is_private) {

  generate_swift_struct_equatable_extension(out, tstruct, is_private);

  if (!is_private && !is_result && !gen_cocoa_) {  // old compiler didn't use debug_descriptions, OR it with gen_cocoa_ so the flag doesn't matter w/ cocoa
    generate_swift_struct_printable_extension(out, tstruct);
  }

  generate_swift_struct_hashable_extension(out, tstruct, is_private);
  generate_swift_struct_thrift_extension(out, tstruct, is_result, is_private);

  out << '\n' << '\n';
}

/**
 * Generate the TStruct protocol implementation.
 *
 * @param tstruct The structure definition
 * @param is_result
 *                Is the struct a result value
 * @param is_private
 *                Is the struct public or private
 */
void t_swift_generator::generate_swift_struct_thrift_extension(ostream& out,
                                                               t_struct* tstruct,
                                                               bool is_result,
                                                               bool is_private) {

  if (tstruct->is_union() && !gen_cocoa_) {
    for (t_field* member : tstruct->get_members()) {
      if (hides_union_type(member, tstruct)) {
        indent(out) << "fileprivate typealias " << hidden_type_alias(member, tstruct) << " = "
                    << type_name(member->get_type()) << '\n'
                    << '\n';
      }
    }
  }

  indent(out) << "extension " << type_name(tstruct) << " : TStruct";

  block_open(out);

  out << '\n';
  if (!gen_cocoa_) {
    /** Swift 3 */
    string access = (is_private) ? (gen_cocoa_ ? "private" : "fileprivate") : "public";
    // generate fieldID's dictionary
    out << indent() << access << " static var fieldIds: [" << library_name("String") << ": "
        << library_name("Int32") << "]";
    block_open(out);
    out << indent() << "return [";
    const vector<t_field*>& fields = tstruct->get_members();
    vector<t_field*>::const_iterator f_iter;
    bool wrote = false;
    for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
      wrote = true;
      out << "\"" << (*f_iter)->get_name() << "\": " << (*f_iter)->get_key() << ", ";
    }
    if (!wrote) {
      // pad a colon
      out << ":";
    }
    out << "]" << '\n';
    block_close(out);
    out << '\n';
    out << indent() << access << " static var structName: " << library_name("String")
        << " { return \"" << tstruct->get_name() << "\" }" << '\n'
        << '\n';

    if (tstruct->is_union()) {
      generate_swift_union_reader(out, tstruct);
    } else {
      generate_swift_struct_reader(out, tstruct, is_private);
    }
    generate_swift_struct_writer(out, tstruct, is_private);
    if (!is_private && has_default_value(tstruct)) {
      generate_swift_struct_default(out, tstruct);
    }
  } else {
    /** Legacy Swift2/Cocoa */

    generate_swift_struct_reader(out, tstruct, is_private);

    if (is_result) {
      generate_old_swift_struct_result_writer(out, tstruct);
    }
    else {
      generate_old_swift_struct_writer(out, tstruct, is_private);
    }
  }

  block_close(out);
  out << '\n';
}

void t_swift_generator::generate_swift_union_reader(ostream& out, t_struct* tstruct) {
  indent(out) << "public static func read(from proto: TProtocol) throws -> " << type_name(tstruct);
  block_open(out);
  indent(out) << "if let ret = try readKnownMember(from: proto)";
  block_open(out);
  indent(out) << "return ret" << '\n';
  block_close(out);
  indent(out) << "throw TProtocolError(error: .invalidData, message: \"Missing required value for "
              << "type: " << tstruct->get_name() << "\")" << '\n';
  block_close(out);
  out << '\n';

  indent(out) << "/// nil if the data has none of the members that this version of the IDL knows"
              << '\n';
  indent(out) << "public static func readKnownMember(from proto: TProtocol) throws -> "
              << type_name(tstruct) << "?";
  block_open(out);
  indent(out) << "try proto.incrementRecursionDepth()" << '\n';
  indent(out) << "defer { proto.decrementRecursionDepth() }" << '\n';
  indent(out) << "_ = try proto.readStructBegin()" << '\n';

  indent(out) << "var ret: " << type_name(tstruct) << "?";
  out << '\n';
  indent(out) << "fields: while true";
  block_open(out);
  out << '\n';
  indent(out) << "let (_, fieldType, fieldID) = try proto.readFieldBegin()" << '\n' << '\n';
  indent(out) << "switch (fieldID, fieldType)";
  block_open(out);
  indent(out) << "case (_, .stop):            break fields" << '\n';

  const vector<t_field*>& fields = tstruct->get_members();
  vector<t_field*>::const_iterator f_iter;
  for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
    indent(out) << "case (" << (*f_iter)->get_key() << ", " << type_to_enum((*f_iter)->get_type()) << "):";
    string padding = "";

    t_type* type = get_true_type((*f_iter)->get_type());
    if (type->is_base_type()) {
      t_base_type::t_base tbase = ((t_base_type*)type)->get_base();
      switch (tbase) {
        case t_base_type::TYPE_STRING:
        case t_base_type::TYPE_DOUBLE:
        case t_base_type::TYPE_UUID:
          padding = "           ";
          break;

        case t_base_type::TYPE_BOOL:
        case t_base_type::TYPE_I8:
          padding = "            ";
          break;
        case t_base_type::TYPE_I16:
        case t_base_type::TYPE_I32:
        case t_base_type::TYPE_I64:
          padding = "             ";
          break;
        default: break;
      }
    } else if (type->is_enum() || type->is_set() || type->is_map()) {
      padding = "             ";
    } else if (type->is_struct() || type->is_xception()) {
      padding = "           ";
    } else if (type->is_list()) {
      padding = "            ";
    }

    // Cases shadow types of the same name inside the union's own extension:
    // name them implicitly then, from the type of "ret" and of the payload. Swift
    // does not find a case like Type after the name of the union either.
    string payload_type = type_name((*f_iter)->get_type(), false, false);
    string member = (*f_iter)->get_name();
    bool implicit
        = type_shadowed_by_member(tstruct->get_name(), tstruct) || needs_implicit_type(*f_iter);
    bool is_union = type->is_struct() && ((t_struct*)type)->is_union();
    if (is_union) {
      out << padding << "if let val = try "
          << (hides_union_type(*f_iter, tstruct) ? hidden_type_alias(*f_iter, tstruct)
                                                 : payload_type)
          << ".readKnownMember(from: proto) { ret = " << (implicit ? "" : type_name(tstruct)) << "."
          << maybe_escape_identifier(member) << "(val: val) }" << '\n';
      continue;
    }
    indent(out) << padding << "ret = " << (implicit ? "" : type_name(tstruct)) << "."
                << maybe_escape_identifier(member) << "(val: try "
                << (type_shadowed_by_member(payload_type, tstruct) ? "" : payload_type)
                << ".read(from: proto))" << '\n';
  }

  indent(out) << "case let (_, unknownType):  try proto.skip(type: unknownType)" << '\n';

  block_close(out);
  indent(out) << "try proto.readFieldEnd()" << '\n';

  block_close(out);
  out << '\n';

  indent(out) << "try proto.readStructEnd()" << '\n';

  indent(out) << "return ret" << '\n';
  block_close(out);
  out << '\n';
}

/**
 * Generates the default value of a struct, for the fields with this type. Each of
 * them could write it out, but then so would the ones of the structs around it.
 */
void t_swift_generator::generate_swift_struct_default(ostream& out, t_struct* tstruct) {
  indent(out) << "/// The value of a field with this type that has none in the data" << '\n';
  indent(out) << "public static var thriftDefault: " << type_name(tstruct);
  block_open(out);
  indent(out) << "return .init(";
  bool first = true;
  for (t_field* tfield : tstruct->get_members()) {
    // A default value from the IDL is a default argument of the initializer.
    if (field_is_optional(tfield) || !idl_default_value(tfield, nullptr).empty()) {
      continue;
    }
    out << (first ? "" : ", ") << argument_label(tfield) << ": ";
    first = false;
    render_default_value(out, tfield->get_type());
  }
  out << ")" << '\n';
  block_close(out);
  out << '\n';
}

/**
 * Generates a function to write a struct or a union to a protocol. (TStruct
 * compliance)
 *
 * @param tstruct The structure definition
 * @param is_private
 *                Is the struct public or private
 */
void t_swift_generator::generate_swift_struct_writer(ostream& out,
                                                     t_struct* tstruct,
                                                     bool is_private) {
  indent(out) << (is_private ? "fileprivate" : "public")
              << " func write(to proto: TProtocol) throws";
  block_open(out);
  indent(out) << "try proto.incrementRecursionDepth()" << '\n';
  indent(out) << "defer { proto.decrementRecursionDepth() }" << '\n';
  indent(out) << "try proto.writeStructBegin(name: \"" << tstruct->get_name() << "\")" << '\n';

  const vector<t_field*>& members = tstruct->get_members();
  bool is_union = tstruct->is_union() && !members.empty();
  if (is_union) {
    indent(out) << "switch self {" << '\n';
  }
  for (t_field* tfield : members) {
    string value = "val";
    if (is_union) {
      indent(out) << "case ." << maybe_escape_identifier(tfield->get_name())
                  << "(let val):" << '\n';
      indent_up();
    } else if (field_is_optional(tfield)) {
      indent(out) << "if let val = " << member("self", tfield);
      block_open(out);
    } else {
      value = member("self", tfield);
    }
    indent(out) << "try proto.writeFieldValue(" << value << ", name: \"" << tfield->get_name()
                << "\", type: " << type_to_enum(tfield->get_type()) << ", id: " << tfield->get_key()
                << ")" << '\n';
    if (is_union) {
      indent_down();
    } else if (field_is_optional(tfield)) {
      block_close(out);
    }
  }
  if (is_union) {
    indent(out) << "}" << '\n';
  }

  indent(out) << "try proto.writeFieldStop()" << '\n';
  indent(out) << "try proto.writeStructEnd()" << '\n';
  block_close(out);
  out << '\n';
}

/**
 * Generates a function to read a struct from
 * from a protocol. (TStruct compliance)
 *
 * @param tstruct The structure definition
 * @param is_private
 *                Is the struct public or private
 */
void t_swift_generator::generate_swift_struct_reader(ostream& out,
                                                     t_struct* tstruct,
                                                     bool is_private) {

  if (!gen_cocoa_) {
    /** Swift 3 case */
    string visibility = is_private ? "fileprivate" : "public";

    indent(out) << visibility << " static func read(from proto: TProtocol) throws -> "
                << type_name(tstruct);

    block_open(out);
    indent(out) << "try proto.incrementRecursionDepth()" << '\n';
    indent(out) << "defer { proto.decrementRecursionDepth() }" << '\n';
    indent(out) << "_ = try proto.readStructBegin()" << '\n';

    const vector<t_field*>& fields = tstruct->get_members();
    vector<t_field*>::const_iterator f_iter;

    for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
      bool optional = field_is_optional(*f_iter) || !reader_default_value(*f_iter, tstruct).empty();
      indent(out) << "var " << reader_local_name(*f_iter) << ": "
                  << type_name((*f_iter)->get_type(), optional, !optional);
      t_type* type = get_true_type((*f_iter)->get_type());
      if (field_is_optional(*f_iter) && type->is_struct() && ((t_struct*)type)->is_union()
          && !idl_default_value(*f_iter, tstruct).empty()) {
        // A union with an unknown member is .some(nil), and does not take the default value
        out << "?";
      }
      out << '\n';
    }

    out << '\n';

    // Loop over reading in fields
    indent(out) << "fields: while true";
    block_open(out);
    out << '\n';

    indent(out) << "let (_, fieldType, fieldID) = try proto.readFieldBegin()" << '\n' << '\n';
    indent(out) << "switch (fieldID, fieldType)";
    block_open(out);
    indent(out) << "case (_, .stop):            break fields" << '\n';


    // Generate deserialization code for known cases
    for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
      indent(out) << "case (" << (*f_iter)->get_key() << ", " << type_to_enum((*f_iter)->get_type()) << "):";
      string padding = "";

      t_type* type = get_true_type((*f_iter)->get_type());
      if (type->is_base_type()) {
        t_base_type::t_base tbase = ((t_base_type*)type)->get_base();
        switch (tbase) {
          case t_base_type::TYPE_STRING:
          case t_base_type::TYPE_DOUBLE:
          case t_base_type::TYPE_UUID:
            padding = "           ";
          break;

          case t_base_type::TYPE_BOOL:
          case t_base_type::TYPE_I8:
            padding = "            ";
          break;
          case t_base_type::TYPE_I16:
          case t_base_type::TYPE_I32:
          case t_base_type::TYPE_I64:
            padding = "             ";
          break;
          default: break;
        }
      } else if (type->is_enum() || type->is_set() || type->is_map()) {
        padding = "             ";
      } else if (type->is_struct() || type->is_xception()) {
        padding = "           ";
      } else if (type->is_list()) {
        padding = "            ";
      }

      // The local is declared with the field's type, so when a member shadows
      // that type the read can name it implicitly.
      string field_type = type_name((*f_iter)->get_type(), false, false);
      out << padding << reader_local_name(*f_iter) << " = try "
          << (type_shadowed_by_member(field_type, tstruct) ? "" : field_type)
          << (field_is_optional(*f_iter) && type->is_struct() && ((t_struct*)type)->is_union()
                  ? ".readKnownMember"
                  : ".read")
          << "(from: proto)" << '\n';
    }

    indent(out) << "case let (_, unknownType):  try proto.skip(type: unknownType)" << '\n';
    block_close(out);
    out << '\n';

    // Read field end marker
    indent(out) << "try proto.readFieldEnd()" << '\n';
    block_close(out);
    out << '\n';
    indent(out) << "try proto.readStructEnd()" << '\n';

    bool has_fields_to_validate = false;
    for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
      if (!field_is_optional(*f_iter) && reader_default_value(*f_iter, tstruct).empty()) {
        has_fields_to_validate = true;
      }
    }
    if (has_fields_to_validate) {
      // performs various checks (e.g. check that all required fields are set)
      indent(out) << "// Required fields" << '\n';

      for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
        if (field_is_optional(*f_iter) || !reader_default_value(*f_iter, tstruct).empty()) {
          continue;
        }
        indent(out) << "try proto.validateValue(" << reader_local_name(*f_iter) << ", "
                    << "named: \"" << (*f_iter)->get_name() << "\")" << '\n';
      }
    }

    out << '\n';

    indent(out) << "return "
                << (type_shadowed_by_member(tstruct->get_name(), tstruct) ? "Self"
                                                                          : type_name(tstruct))
                << "(";
    for (f_iter = fields.begin(); f_iter != fields.end();) {
      out << argument_label(*f_iter) << ": " << reader_local_name(*f_iter);
      string default_value = reader_default_value(*f_iter, tstruct);
      if (!default_value.empty()) {
        out << " ?? " << default_value;
      }
      if (++f_iter != fields.end()) {
        out << ", ";
      }
    }

  } else {
    /** Legacy Swif2/Cocoa case */
    string visibility = is_private ? "private" : "public";

    indent(out) << visibility << " static func readValueFromProtocol(__proto: TProtocol) throws -> "
                << tstruct->get_name();

    block_open(out);
    out << '\n';
    indent(out) << "try __proto.readStructBegin()" << '\n' << '\n';

    const vector<t_field*>& fields = tstruct->get_members();
    vector<t_field*>::const_iterator f_iter;

    for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
      bool optional = field_is_optional(*f_iter);
      indent(out) << "var " << maybe_escape_identifier((*f_iter)->get_name()) << " : "
                  << type_name((*f_iter)->get_type(), optional, !optional) << '\n';
    }

    out << '\n';

    // Loop over reading in fields
    indent(out) << "fields: while true";
    block_open(out);
    out << '\n';

    indent(out) << "let (_, fieldType, fieldID) = try __proto.readFieldBegin()" << '\n' << '\n';
    indent(out) << "switch (fieldID, fieldType)";

    block_open(out);

    indent(out) << "case (_, .STOP):" << '\n';
    indent_up();
    indent(out) << "break fields" << '\n' << '\n';
    indent_down();

    // Generate deserialization code for known cases
    for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {

      indent(out) << "case (" << (*f_iter)->get_key() << ", " << type_to_enum((*f_iter)->get_type()) << "):" << '\n';
      indent_up();
      indent(out) << maybe_escape_identifier((*f_iter)->get_name()) << " = try __proto.readValue() as "
                  << type_name((*f_iter)->get_type()) << '\n' << '\n';
      indent_down();

    }

    indent(out) << "case let (_, unknownType):" << '\n';
    indent_up();
    indent(out) << "try __proto.skipType(unknownType)" << '\n';
    indent_down();
    block_close(out);
    out << '\n';

    // Read field end marker
    indent(out) << "try __proto.readFieldEnd()" << '\n';

    block_close(out);
    out << '\n';
    indent(out) << "try __proto.readStructEnd()" << '\n';
    out << '\n';

    if (struct_has_required_fields(tstruct)) {
      // performs various checks (e.g. check that all required fields are set)
      indent(out) << "// Required fields" << '\n';

      for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
        if (field_is_optional(*f_iter)) {
          continue;
        }
        indent(out) << "try __proto.validateValue(" << (*f_iter)->get_name() << ", "
                    << "named: \"" << (*f_iter)->get_name() << "\")" << '\n';
      }
    }

    out << '\n';

    indent(out) << "return " << tstruct->get_name() << "(";
    for (f_iter = fields.begin(); f_iter != fields.end();) {
      out << (*f_iter)->get_name() << ": " << maybe_escape_identifier((*f_iter)->get_name());
      if (++f_iter != fields.end()) {
        out << ", ";
      }
    }
  }
  out << ")" << '\n';

  block_close(out);

  out << '\n';
}

/**
 * Generates a function to write a struct to
 * a protocol. (TStruct compliance) ONLY FOR SWIFT2/COCOA
 *
 * @param tstruct The structure definition
 * @param is_private
 *                Is the struct public or private
 */
void t_swift_generator::generate_old_swift_struct_writer(ostream& out,
                                                         t_struct* tstruct,
                                                         bool is_private) {

  string visibility = is_private ? "private" : "public";

  indent(out) << visibility << " static func writeValue(__value: " << tstruct->get_name()
              << ", toProtocol __proto: TProtocol) throws";
  block_open(out);
  out << '\n';

  string name = tstruct->get_name();
  const vector<t_field*>& fields = tstruct->get_members();
  vector<t_field*>::const_iterator f_iter;

  indent(out) << "try __proto.writeStructBeginWithName(\"" << name << "\")" << '\n';
  out << '\n';

  for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
    t_field *tfield = *f_iter;

    bool optional = field_is_optional(tfield);
    if (optional) {
      indent(out) << "if let " << maybe_escape_identifier(tfield->get_name())
                  << " = __value." << maybe_escape_identifier(tfield->get_name());
      block_open(out);
    }

    indent(out) << "try __proto.writeFieldValue("
                << (optional ? "" : "__value.") << maybe_escape_identifier(tfield->get_name()) << ", "
                << "name: \"" << tfield->get_name() << "\", "
                << "type: " << type_to_enum(tfield->get_type()) << ", "
                << "id: " << tfield->get_key() << ")" << '\n';

    if (optional) {
      block_close(out);
    }

    out << '\n';
  }

  indent(out) << "try __proto.writeFieldStop()" << '\n' << '\n';
  indent(out) << "try __proto.writeStructEnd()" << '\n';
  block_close(out);
  out << '\n';
}

/**
 * Generates a function to read a struct from
 * from a protocol. (TStruct compliance)  ONLY FOR SWIFT 2/COCOA
 *
 * This is specifically a function result. Only
 * the first available field is written.
 *
 * @param tstruct The structure definition
 */
void t_swift_generator::generate_old_swift_struct_result_writer(ostream& out, t_struct* tstruct) {

  indent(out) << "private static func writeValue(__value: " << tstruct->get_name()
              << ", toProtocol __proto: TProtocol) throws";
  block_open(out);
  out << '\n';
  string name = tstruct->get_name();
  const vector<t_field*>& fields = tstruct->get_members();
  vector<t_field*>::const_iterator f_iter;
  indent(out) << "try __proto.writeStructBeginWithName(\"" << name << "\")" << '\n';
  out << '\n';

  for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
    t_field *tfield = *f_iter;

    indent(out) << "if let result = __value." << (*f_iter)->get_name();

    block_open(out);

    indent(out) << "try __proto.writeFieldValue(result, "
                << "name: \"" << tfield->get_name() << "\", "
                << "type: " << type_to_enum(tfield->get_type()) << ", "
                << "id: " << tfield->get_key() << ")" << '\n';

    block_close(out);
  }
  // Write the struct map
  indent(out) << "try __proto.writeFieldStop()" << '\n' << '\n';
  indent(out) << "try __proto.writeStructEnd()" << '\n';
  block_close(out);
  out << '\n';
}

/**
 * Generates a description method for the given struct
 *
 * @param tstruct The struct definition
 */
void t_swift_generator::generate_swift_struct_printable_extension(ostream& out, t_struct* tstruct) {

  // Allow use of debugDescription so the app can add description via a category/extension

  const vector<t_field*>& fields = tstruct->get_members();
  vector<t_field*>::const_iterator f_iter;

  bool debug = debug_descriptions_;
  if (!gen_cocoa_ && tstruct->get_field_by_name(debug ? "debugDescription" : "description")) {
    debug = !debug; // a field has that name: Swift then uses the other description
    if (tstruct->get_field_by_name(debug ? "debugDescription" : "description")) {
      return;
    }
  }

  indent(out) << "extension " << type_name(tstruct) << " : "
              << library_name(debug ? "CustomDebugStringConvertible" : "CustomStringConvertible");

  block_open(out);
  out << '\n';
  indent(out) << "public var " << (debug && !gen_cocoa_ ? "debugDescription" : "description")
              << " : " << library_name("String");
  block_open(out);
  indent(out) << "var desc = \"" << tstruct->get_name();

  if (!gen_cocoa_) {
    if (!tstruct->is_union()) {
      out << "(\"" << '\n';
      for (f_iter = fields.begin(); f_iter != fields.end();) {
        indent(out) << "desc += \"" << (*f_iter)->get_name() << "=\\("
                    << (type_shadowed_by_member("String", tstruct) ? "Swift.String"
                                                                   : library_name("String"))
                    << "(describing: " << member("self", *f_iter) << "))";
        if (++f_iter != fields.end()) {
          out << ", ";
        }
        out << "\"" << '\n';
      }
      indent(out) << "desc += \")\"" << '\n';
    } else {
      out << ".\"" << '\n';
      indent(out) << "switch self {" << '\n';
      for (f_iter = fields.begin(); f_iter != fields.end();f_iter++) {
        indent(out) << "case ." << maybe_escape_identifier((*f_iter)->get_name())
                    << "(let val): " << "desc += \"" << (*f_iter)->get_name() << "(val: \\(val))\""
                    << '\n';
      }
      indent(out) << "}" << '\n';
    }
  } else {
    out << "(\"" << '\n';
    for (f_iter = fields.begin(); f_iter != fields.end();) {
      indent(out) << "desc += \"" << (*f_iter)->get_name() << "=\\(self." << property_name(*f_iter)
                  << ")";
      if (++f_iter != fields.end()) {
        out << ", ";
      }
      out << "\"" << '\n';
    }
    indent(out) << "desc += \")\"" << '\n';
  }

  indent(out) << "return desc" << '\n';
  block_close(out);
  out << '\n';
  block_close(out);
  out << '\n';
}

/**
 * Generates a thrift service.  In Swift this consists of a
 * protocol definition and a client (with it's implementation
 * separated into exts file).
 *
 * @param tservice The service definition
 */
void t_swift_generator::generate_service(t_service* tservice) {

  generate_swift_service_protocol(f_decl_, tservice);
  generate_swift_service_client(f_decl_, tservice);
  if (async_clients_) {
    generate_swift_service_protocol_async(f_decl_, tservice);
    generate_swift_service_client_async(f_decl_, tservice);
  }
  generate_swift_service_server(f_decl_, tservice);

  generate_swift_service_helpers(tservice);

  generate_swift_service_client_implementation(f_impl_, tservice);
  if (async_clients_) {
    generate_swift_service_client_async_implementation(f_impl_, tservice);
  }
  generate_swift_service_server_implementation(f_impl_, tservice);
}

/**
 * Generates structs for all the service return types
 *
 * @param tservice The service
 */
void t_swift_generator::generate_swift_service_helpers(t_service* tservice) {
  vector<t_function*> functions = tservice->get_functions();
  vector<t_function*>::iterator f_iter;
  for (f_iter = functions.begin(); f_iter != functions.end(); ++f_iter) {

    t_struct* ts = (*f_iter)->get_arglist();

    string qname = function_args_helper_struct_type(tservice, *f_iter);

    t_struct qname_ts = t_struct(ts->get_program(), qname);

    const vector<t_field*>& members = ts->get_members();
    vector<t_field*>::const_iterator m_iter;
    for (m_iter = members.begin(); m_iter != members.end(); ++m_iter) {
      qname_ts.append(*m_iter);
    }

    generate_swift_struct(f_impl_, &qname_ts, true);
    generate_swift_struct_implementation(f_impl_, &qname_ts, false, true);
    generate_function_helpers(tservice, *f_iter);
  }
}

string t_swift_generator::function_result_helper_struct_type(t_service *tservice, t_function* tfunction) {
  if (tfunction->is_oneway()) {
    return tservice->get_name() + "_" + tfunction->get_name();
  } else {
    return tservice->get_name() + "_" + tfunction->get_name() + "_result";
  }
}

string t_swift_generator::function_args_helper_struct_type(t_service *tservice, t_function* tfunction) {
  return tservice->get_name() + "_" + tfunction->get_name() + "_args";
}

/**
 * Generates a struct and helpers for a function.
 *
 * @param tfunction The function
 */
void t_swift_generator::generate_function_helpers(t_service *tservice, t_function* tfunction) {
  if (tfunction->is_oneway()) {
    return;
  }

  // create a result struct with a success field of the return type,
  // and a field for each type of exception thrown
  t_struct result(program_, function_result_helper_struct_type(tservice, tfunction));
  if (!tfunction->get_returntype()->is_void()) {
    t_field* success = new t_field(tfunction->get_returntype(), "success", 0);
    success->set_req(t_field::T_OPTIONAL);
    result.append(success);
  }

  t_struct* xs = tfunction->get_xceptions();
  const vector<t_field*>& fields = xs->get_members();
  vector<t_field*>::const_iterator f_iter;
  for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
    t_field *x = *f_iter;
    t_field *ox = new t_field(x->get_type(), x->get_name(), x->get_key());
    ox->set_req(t_field::T_OPTIONAL);
    result.append(ox);
  }

  // generate the result struct
  generate_swift_struct(f_impl_, &result, true);
  generate_swift_struct_implementation(f_impl_, &result, true, true);

  for (f_iter = result.get_members().begin(); f_iter != result.get_members().end(); ++f_iter) {
    delete *f_iter;
  }
}

/**
 * Generates a service protocol definition.
 *
 * @param tservice The service to generate a protocol definition for
 */
void t_swift_generator::generate_swift_service_protocol(ostream& out, t_service* tservice) {
  if (!gen_cocoa_) {
    string doc = tservice->get_doc();
    generate_docstring(out, doc);

    indent(out) << "public protocol " << type_name(tservice);
    t_service* parent = tservice->get_extends();
    if (parent != nullptr) {
      out << " : " << type_name(parent);
    }
    block_open(out);
    out << '\n';

    vector<t_function*> functions = tservice->get_functions();
    vector<t_function*>::iterator f_iter;

    for (f_iter = functions.begin(); f_iter != functions.end(); ++f_iter) {
      function_docstring(out, *f_iter);
      indent(out) << function_signature(*f_iter) << '\n' << '\n';
    }

  } else {
    indent(out) << "public protocol " << tservice->get_name();
    block_open(out);

    vector<t_function*> functions = tservice->get_functions();
    vector<t_function*>::iterator f_iter;

    for (f_iter = functions.begin(); f_iter != functions.end(); ++f_iter) {
      out << '\n';
      indent(out) << function_signature(*f_iter) << "  // exceptions: ";
      t_struct* xs = (*f_iter)->get_xceptions();
      const vector<t_field*>& xceptions = xs->get_members();
      vector<t_field*>::const_iterator x_iter;
      for (x_iter = xceptions.begin(); x_iter != xceptions.end(); ++x_iter) {
        out << type_name((*x_iter)->get_type()) + ", ";
      }
      out << '\n';
    }
  }
  block_close(out);
  out << '\n';
}

/**
 * Generates an asynchronous service protocol definition.
 *
 * @param tservice The service to generate a protocol definition for
 */
void t_swift_generator::generate_swift_service_protocol_async(ostream& out, t_service* tservice) {
  if (!gen_cocoa_) {
    string doc = tservice->get_doc();
    generate_docstring(out, doc);
  }
  indent(out) << "public protocol " << tservice->get_name() << "Async";
  t_service* parent = tservice->get_extends();
  if (parent != nullptr && !gen_cocoa_) {
    out << " : " << qualified_name(parent, parent->get_name()) << "Async";
  }

  block_open(out);
  if (!gen_cocoa_) {  out << '\n'; }

  vector<t_function*> functions = tservice->get_functions();
  vector<t_function*>::iterator f_iter;

  if (!gen_cocoa_) {
    for (f_iter = functions.begin(); f_iter != functions.end(); ++f_iter) {
      async_function_docstring(out, *f_iter);
      indent(out) << async_function_signature(*f_iter) << '\n' << '\n';
    }
  } else {
    for (f_iter = functions.begin(); f_iter != functions.end(); ++f_iter) {
      out << '\n';
      indent(out) << async_function_signature(*f_iter) << '\n';
      if (promise_kit_) {
        indent(out) << promise_function_signature(*f_iter) << '\n';
      } //
      out << '\n';
    }
  }
  block_close(out);
  out << '\n';
}

/**
 * Generates a service client interface definition.
 *
 * @param tservice The service to generate a client interface definition for
 */
void t_swift_generator::generate_swift_service_client(ostream& out, t_service* tservice) {
  if (!gen_cocoa_) {
    indent(out) << "open class " << tservice->get_name() << "Client";// : "

    // Inherit from ParentClient
    t_service* parent = tservice->get_extends();
    out << " : "
        << (parent == nullptr ? "TClient" : qualified_name(parent, parent->get_name() + "Client"));
    out <<  " /* , " << tservice->get_name() << " */";
    block_open(out);
    out << '\n';
  } else {
    // a
    indent(out) << "public class " << tservice->get_name() << "Client /* : " << tservice->get_name() << " */";
    block_open(out);
    out << '\n';

    indent(out) << "let __inProtocol : TProtocol" << '\n' << '\n';
    indent(out) << "let __outProtocol : TProtocol" << '\n' << '\n';
    indent(out) << "public init(inoutProtocol: TProtocol)";
    block_open(out);

    indent(out) << "__inProtocol = inoutProtocol" << '\n';
    indent(out) << "__outProtocol = inoutProtocol" << '\n';
    block_close(out);
    out << '\n';

    indent(out) << "public init(inProtocol: TProtocol, outProtocol: TProtocol)";
    block_open(out);
    indent(out) << "__inProtocol = inProtocol" << '\n';
    indent(out) << "__outProtocol = outProtocol" << '\n';
    block_close(out);
    out << '\n';
  }

  block_close(out);
  out << '\n';
}

/**
 * Generates a service client interface definition.
 *
 * @param tservice The service to generate a client interface definition for
 */
void t_swift_generator::generate_swift_service_client_async(ostream& out, t_service* tservice) {
  if (!gen_cocoa_) {
    indent(out) << "open class " << tservice->get_name() << "AsyncClient<"
                << generic_name("Protocol") << ": TProtocol, " << generic_name("Factory")
                << ": TAsyncTransportFactory>"; // : "

    // Inherit from ParentClient
    t_service* parent = tservice->get_extends();

    out << " : "
        << (parent == nullptr ? "TAsyncClient"
                              : qualified_name(parent, parent->get_name() + "AsyncClient"))
        << "<" << generic_name("Protocol") << ", " << generic_name("Factory") << ">";
    out <<  " /* , " << tservice->get_name() << " */";

    block_open(out);
    out << '\n';
  } else {
    indent(out) << "public class " << tservice->get_name() << "AsyncClient /* : " << tservice->get_name() << " */";
    block_open(out);
    out << '\n';

    indent(out) << "let __protocolFactory : TProtocolFactory" << '\n' << '\n';
    indent(out) << "let __transportFactory : TAsyncTransportFactory" << '\n' << '\n';
    indent(out) << "public init(protocolFactory: TProtocolFactory, transportFactory: TAsyncTransportFactory)";
    block_open(out);

    indent(out) << "__protocolFactory = protocolFactory" << '\n';
    indent(out) << "__transportFactory = transportFactory" << '\n';
    block_close(out);
    out << '\n';
  }
  block_close(out);
  out << '\n';
}

/**
 * Generates a service server interface definition. In other words,
 * the TProcess implementation for the service definition.
 *
 * @param tservice The service to generate a client interface definition for
 */
void t_swift_generator::generate_swift_service_server(ostream& out, t_service* tservice) {
  if (!gen_cocoa_) {
    indent(out) << "open class " << tservice->get_name() << "Processor /* " << tservice->get_name() << " */";

    block_open(out);
    out << '\n';
    out << indent() << handlers_visibility() << "typealias ProcessorHandlerDictionary = ["
        << library_name("String") << ": (" << library_name("Int32") << ", TProtocol, TProtocol, "
        << type_name(tservice) << ") throws -> " << library_name("Void") << "]" << '\n'
        << '\n'
        << indent() << "public var service: " << type_name(tservice) << '\n'
        << '\n'
        << indent() << "public required init(service: " << type_name(tservice) << ")";
  } else {
    indent(out) << "public class " << tservice->get_name() << "Processor : NSObject /* "
                << tservice->get_name() << " */";
    block_open(out);
    out << '\n';

    out << indent() << "typealias ProcessorHandlerDictionary = "
        << "[String: (Int, TProtocol, TProtocol, " << tservice->get_name() << ") throws -> Void]" << '\n'
        << '\n'
        << indent() << "let service : " << tservice->get_name() << '\n'
        << '\n'
        << indent() << "public init(service: " << tservice->get_name() << ")";
  }

  block_open(out);
  indent(out) << "self.service = service" << '\n';
  block_close(out);
  out << '\n';

  block_close(out);
  out << '\n';
}

/**
 * Generates a function that will send the arguments
 * for a service function via a protocol.
 *
 * @param tservice  The service to generate
 * @param tfunction The function to generate
 * @param needs_protocol
 *                  Whether the first parameter must be a protocol or if
 *                  the protocol is to be assumed
 */
void t_swift_generator::generate_swift_service_client_send_function_implementation(ostream& out,
                                                                                   t_service *tservice,
                                                                                   t_function* tfunction,
                                                                                   bool needs_protocol) {

  string funname = tfunction->get_name();

  t_function send_function(g_type_bool,
                           "send_" + tfunction->get_name(),
                           tfunction->get_arglist());

  string argsname = function_args_helper_struct_type(tservice, tfunction);
  t_struct* arg_struct = tfunction->get_arglist();

  string proto = needs_protocol ? (gen_cocoa_ ? "__outProtocol" : "on outProtocol") : "";
  // Open function
  indent(out) << "private func " << send_function.get_name() << "("
              << argument_list(tfunction->get_arglist(), proto, true)
              << ") throws";
  block_open(out);
  if (!gen_cocoa_) {
    // Serialize the request
    if (!needs_protocol) {
      indent(out) << "sequenceID &+= 1" << '\n';
    }
    indent(out) << "try outProtocol.writeMessageBegin(name: \"" << funname << "\", "
                << "type: " << (tfunction->is_oneway() ? ".oneway" : ".call") << ", "
                << "sequenceID: " << (needs_protocol ? "0" : "sequenceID") << ")" << '\n';

    indent(out) << "let args = " << argsname << "(";

    // write out function parameters

    const vector<t_field*>& fields = arg_struct->get_members();
    vector<t_field*>::const_iterator f_iter;

    for (f_iter = fields.begin(); f_iter != fields.end();) {
      t_field *tfield = (*f_iter);
      out << argument_label(tfield) << ": " << parameter_value(tfield, arg_struct, true);
      if (++f_iter != fields.end()) {
        out << ", ";
      }
    }
    out << ")" << '\n';
    indent(out) << "try args.write(to: outProtocol)" << '\n';
    indent(out) << "try outProtocol.writeMessageEnd()" << '\n';
  } else {
    out << '\n';

    // Serialize the request
    indent(out) << "try __outProtocol.writeMessageBeginWithName(\"" << funname << "\", "
                << "type: " << (tfunction->is_oneway() ? ".ONEWAY" : ".CALL") << ", "
                << "sequenceID: 0)" << '\n';

    out << '\n';

    indent(out) << "let __args = " << argsname << "(";

    // write out function parameters

    const vector<t_field*>& fields = arg_struct->get_members();
    vector<t_field*>::const_iterator f_iter;

    for (f_iter = fields.begin(); f_iter != fields.end();) {
      t_field *tfield = (*f_iter);
      out << tfield->get_name() << ": " << tfield->get_name();
      if (++f_iter != fields.end()) {
        out << ", ";
      }
    }
    out << ")" << '\n';
    indent(out) << "try " << argsname << ".writeValue(__args, toProtocol: __outProtocol)" << '\n' << '\n';
    indent(out) << "try __outProtocol.writeMessageEnd()" << '\n';
  }

  block_close(out);
  out << '\n';
}

/**
 * Generates a function that will recv the result for a
 * service function via a protocol.
 *
 * @param tservice  The service to generate
 * @param tfunction The function to generate
 * @param needs_protocol
 *                  Whether the first parameter must be a protocol or if
 *                  the protocol is to be assumed
 */
void t_swift_generator::generate_swift_service_client_recv_function_implementation(ostream& out,
                                                                                   t_service* tservice,
                                                                                   t_function* tfunction,
                                                                                   bool needs_protocol) {

  // Open function
  indent(out) << "private func recv_" << tfunction->get_name() << "(";
  if (!gen_cocoa_) {
    if (needs_protocol) {
      out << "on inProtocol: TProtocol";
    }
    out << ") throws";
    if (!tfunction->get_returntype()->is_void()) {
      out << " -> " << type_name(tfunction->get_returntype());
    }

    block_open(out);

    // check for an exception, and that the reply belongs to this call

    indent(out) << "try inProtocol.readResultMessageBegin(name: \"" << tfunction->get_name()
                << "\", sequenceID: " << (needs_protocol ? "0" : "sequenceID") << ")" << '\n';

    string resultname = function_result_helper_struct_type(tservice, tfunction);
    indent(out);
    if (!tfunction->get_returntype()->is_void() || !tfunction->get_xceptions()->get_members().empty()) {
      out << "let result = ";
    } else {
      out << "_ = ";
    }

    string return_type_name = type_name(tfunction->get_returntype());
    out << "try " << resultname << ".read(from: inProtocol)" << '\n';

    indent(out) << "try inProtocol.readMessageEnd()" << '\n' << '\n';

    // Exceptions first: a reply that has a result as well must not hide them.
    t_struct* xs = tfunction->get_xceptions();
    const vector<t_field*>& xceptions = xs->get_members();
    vector<t_field*>::const_iterator x_iter;

    for (x_iter = xceptions.begin(); x_iter != xceptions.end(); ++x_iter) {
      string name = maybe_escape_identifier((*x_iter)->get_name());
      indent(out) << "if let " << name << " = result." << property_name(*x_iter);
      block_open(out);
      indent(out) << "throw " << name << '\n';
      block_close(out);
    }

    // Careful, only return result.success if not a void function
    if (!tfunction->get_returntype()->is_void()) {
      indent(out) << "if let success = result.success";
      block_open(out);
      indent(out) << "return success" << '\n';
      block_close(out);
      indent(out) << "throw TApplicationError(error: .missingResult(methodName: \""
                  << tfunction->get_name() << "\"))" << '\n';
    }
  } else {
    if (needs_protocol) {
      out << "__inProtocol: TProtocol";
    }

    out << ") throws";

    if (!tfunction->get_returntype()->is_void()) {
      out << " -> " << type_name(tfunction->get_returntype());
    }

    block_open(out);

    // check for an exception
    out << '\n';
    indent(out) << "try __inProtocol.readResultMessageBegin() " << '\n' << '\n';
    string resultname = function_result_helper_struct_type(tservice, tfunction);
    indent(out);
    if (!tfunction->get_returntype()->is_void() || !tfunction->get_xceptions()->get_members().empty()) {
      out << "let __result = ";
    }
    out << "try " << resultname << ".readValueFromProtocol(__inProtocol)" << '\n' << '\n';

    indent(out) << "try __inProtocol.readMessageEnd()" << '\n' << '\n';

    // Careful, only return _result if not a void function
    if (!tfunction->get_returntype()->is_void()) {
      indent(out) << "if let __success = __result.success";
      block_open(out);
      indent(out) << "return __success" << '\n';
      block_close(out);
    }

    t_struct* xs = tfunction->get_xceptions();
    const vector<t_field*>& xceptions = xs->get_members();
    vector<t_field*>::const_iterator x_iter;

    for (x_iter = xceptions.begin(); x_iter != xceptions.end(); ++x_iter) {
      indent(out) << "if let " << (*x_iter)->get_name() << " = __result." << (*x_iter)->get_name();
      block_open(out);
      indent(out) << "throw " << (*x_iter)->get_name() << '\n';
      block_close(out);
    }

    // If you get here it's an exception, unless a void function
    if (!tfunction->get_returntype()->is_void()) {
      indent(out) << "throw NSError(" << '\n';
      indent_up();
      indent(out) << "domain: TApplicationErrorDomain, " << '\n';
      indent(out) << "code: Int(TApplicationError.MissingResult.rawValue)," << '\n';
      indent(out) << "userInfo: [TApplicationErrorMethodKey: \"" << tfunction->get_name() << "\"])" << '\n';
      indent_down();
    }
  }

  // Close function
  block_close(out);
  out << '\n';
}

/**
 * Generates an invocation of a given the send function for the
 * service function.
 *
 * @param tfunction The service to generate an implementation for
 */
void t_swift_generator::generate_swift_service_client_send_function_invocation(ostream& out,
                                                                               t_function* tfunction) {

  indent(out) << "try send_" << tfunction->get_name() << "(";

  t_struct* arg_struct = tfunction->get_arglist();

  const vector<t_field*>& fields = arg_struct->get_members();
  vector<t_field*>::const_iterator f_iter;

  for (f_iter = fields.begin(); f_iter != fields.end();) {
    out << argument_label(*f_iter) << ": " << parameter_value(*f_iter, arg_struct, true);
    if (++f_iter != fields.end()) {
      out << ", ";
    }
  }

  out << ")" << '\n';
}

/**
 * Generates an invocation of a given the send function for the
 * service function. This is for asynchronous protocols.
 *
 * @param tfunction The service to generate an implementation for
 */
void t_swift_generator::generate_swift_service_client_send_async_function_invocation(ostream& out,
                                                                                     t_function* tfunction) {

  t_struct* arg_struct = tfunction->get_arglist();
  const vector<t_field*>& fields = arg_struct->get_members();
  vector<t_field*>::const_iterator f_iter;

  if (!gen_cocoa_) {
    indent(out) << "try send_" << tfunction->get_name() << "(on: proto";
  } else {
    indent(out) << "try send_" << tfunction->get_name() << "(__protocol"; //
  }

  for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
    out << ", " << argument_label(*f_iter) << ": " << parameter_value(*f_iter, arg_struct, true);
  }

  out << ")" << '\n';
}

/**
 * Generates a service client protocol implementation via extension.
 *
 * @param tservice The service to generate an implementation for
 */
void t_swift_generator::generate_swift_service_client_implementation(ostream& out,
                                                                     t_service* tservice) {

  string name = tservice->get_name() + "Client";
  indent(out) << "extension " << name << " : " << type_name(tservice);
  block_open(out);
  out << '\n';

  // generate client method implementations
  vector<t_function*> functions = tservice->get_functions();
  vector<t_function*>::const_iterator f_iter;
  for (f_iter = functions.begin(); f_iter != functions.end(); ++f_iter) {

    generate_swift_service_client_send_function_implementation(out, tservice, *f_iter, false);

    if (!(*f_iter)->is_oneway()) {
      generate_swift_service_client_recv_function_implementation(out, tservice, *f_iter, false);
    }

    // Open function
    indent(out) << "public " << function_signature(*f_iter);
    block_open(out);

    if (gen_cocoa_) { out << '\n'; }

    generate_swift_service_client_send_function_invocation(out, *f_iter);
    if (!gen_cocoa_) {
      indent(out) << "try outProtocol.transport.flush()" << '\n';
    } else {
      out << '\n';
      indent(out) << "try __outProtocol.transport().flush()" << '\n' << '\n';
    }

    if (!(*f_iter)->is_oneway()) {
      if ((*f_iter)->get_returntype()->is_void()) {
        indent(out) << "try recv_" << (*f_iter)->get_name() << "()" << '\n';
      } else {
        indent(out) << "return try recv_" << (*f_iter)->get_name() << "()" << '\n';
      }
    }
    block_close(out);
    out << '\n';
  }
  block_close(out);
  out << '\n';
}

/**
 * Generates a service asynchronous client protocol implementation via extension.
 *
 * @param tservice The service to generate an implementation for
 */
void t_swift_generator::generate_swift_service_client_async_implementation(ostream& out, t_service* tservice) {
  if (gen_cocoa_) {
    generate_old_swift_service_client_async_implementation(out, tservice);
    return;
  }
  string name = tservice->get_name() + "AsyncClient";
  string protocol_name = tservice->get_name() + "Async";

  indent(out) << "extension " << name << " : " << protocol_name;
  block_open(out);
  out << '\n';

  // generate client method implementations
  vector<t_function*> functions = tservice->get_functions();
  vector<t_function*>::const_iterator f_iter;
  for (f_iter = functions.begin(); f_iter != functions.end(); ++f_iter) {

    generate_swift_service_client_send_function_implementation(out, tservice, *f_iter, true);

    if (!(*f_iter)->is_oneway()) {
      generate_swift_service_client_recv_function_implementation(out, tservice, *f_iter, true);
    }

    indent(out) << "public " << async_function_signature(*f_iter);
    block_open(out);
    out << '\n';
    string error_completion_call = "completion(.failure(error))";
    out << indent() << "let transport   = factory.newTransport()" << '\n'
        << indent() << "let proto = " << generic_name("Protocol") << "(on: transport)" << '\n'
        << '\n';

    out << indent() << "do";
    block_open(out);

    generate_swift_service_client_send_async_function_invocation(out, *f_iter);

    indent_down();
    out << indent() << "} catch let error {" << '\n';
    indent_up();
    out << indent() << error_completion_call << '\n' << indent() << "return" << '\n';
    block_close(out);

    out << '\n';

    bool ret_is_void = (*f_iter)->get_returntype()->is_void();
    bool is_oneway = (*f_iter)->is_oneway();

    indent(out) << "transport.flush";
    block_open(out);
    out << indent() << "(trans, error) in" << '\n' << '\n';
    out << indent() << "if let error = error";
    block_open(out);
    out << indent() << error_completion_call << '\n' << indent() << "return" << '\n';
    block_close(out);

    if (!is_oneway) {
      out << indent() << "do";
      block_open(out);
      indent(out);
      if (!ret_is_void) {
        out << "let result = ";
      }
      out << "try self.recv_" << (*f_iter)->get_name() << "(on: proto)" << '\n';

      out << indent()
          << (ret_is_void ? "completion(.success(" + library_name("Void") + "()))"
                          : "completion(.success(result))")
          << '\n';
      indent_down();
      out << indent() << "} catch let error {" << '\n';
      indent_up();
      out << indent() << error_completion_call << '\n';

      block_close(out);
    } else {
      out << indent() << "completion(.success(" + library_name("Void") + "()))" << '\n';
    }
    block_close(out);
    block_close(out);

  }
  block_close(out);
  out << '\n';
}

void t_swift_generator::generate_old_swift_service_client_async_implementation(ostream& out,
                                                                               t_service* tservice) {

  string name = tservice->get_name() + "AsyncClient";
  string protocol_name = tservice->get_name() + "Async";

  indent(out) << "extension " << name << " : " << protocol_name;
  block_open(out);
  out << '\n';

  // generate client method implementations
  vector<t_function*> functions = tservice->get_functions();
  vector<t_function*>::const_iterator f_iter;
  for (f_iter = functions.begin(); f_iter != functions.end(); ++f_iter) {

    generate_swift_service_client_send_function_implementation(out, tservice, *f_iter, true);

    if (!(*f_iter)->is_oneway()) {
      generate_swift_service_client_recv_function_implementation(out, tservice, *f_iter, true);
    }

    indent(out) << "public " << async_function_signature(*f_iter);
    block_open(out);
    out << '\n';

    out << indent() << "let __transport = __transportFactory.newTransport()" << '\n'
        << indent() << "let __protocol = __protocolFactory.newProtocolOnTransport(__transport)" << '\n'
        << '\n';

    generate_swift_service_client_send_async_function_invocation(out, *f_iter);
    out << '\n';

    indent(out) << "__transport.flushWithCompletion(";

    if ((*f_iter)->is_oneway()) {
      out << "success, failure: failure)" << '\n';
    }
    else {
      block_open(out);
      indent(out) << "do";
      block_open(out);

      indent(out);
      if (!(*f_iter)->get_returntype()->is_void()) {
        out << "let result = ";
      }
      out << "try self.recv_" << (*f_iter)->get_name() << "(__protocol)" << '\n';

      out << indent() << "success(";
      if (!(*f_iter)->get_returntype()->is_void()) {
        out << "result";
      }
      out << ")" << '\n';

      block_close(out);
      indent(out) << "catch let error";
      block_open(out);
      indent(out) << "failure(error as NSError)" << '\n';
      block_close(out);
      block_close(out);
      indent(out) << ", failure: failure)" << '\n';
    }

    block_close(out);
    out << '\n';

    // Promise function
    if (promise_kit_) {

      indent(out) << "public " << promise_function_signature(*f_iter);
      block_open(out);

      out << indent() << "let (__promise, __fulfill, __reject) = Promise<" << type_name((*f_iter)->get_returntype()) << ">.pendingPromise()" << '\n' << '\n'
          << indent() << "let __transport = __transportFactory.newTransport()" << '\n'
          << indent() << "let __protocol = __protocolFactory.newProtocolOnTransport(__transport)" << '\n'
          << '\n';

      generate_swift_service_client_send_async_function_invocation(out, *f_iter);
      out << '\n';
      indent(out) << "__transport.flushWithCompletion(";

      if ((*f_iter)->is_oneway()) {
        out << "{ __fulfill() }, failure: { __reject($0) })" << '\n';
      }
      else {
        block_open(out);
        indent(out) << "do";
        block_open(out);

        indent(out);
        if (!(*f_iter)->get_returntype()->is_void()) {
          out << "let result = ";
        }
        out << "try self.recv_" << (*f_iter)->get_name() << "(__protocol)" << '\n';

        out << indent() << "__fulfill(";
        if (!(*f_iter)->get_returntype()->is_void()) {
          out << "result";
        }
        out << ")" << '\n';

        block_close(out);
        indent(out) << "catch let error";
        block_open(out);
        indent(out) << "__reject(error)" << '\n';
        block_close(out);
        block_close(out);

        indent(out) << ", failure: { error in " << '\n';
        indent_up();
        indent(out) << "__reject(error)" << '\n';
        indent_down();
        indent(out) << "})" << '\n';
      }

      indent(out) << "return __promise" << '\n';
      block_close(out);
      out << '\n';

    }

  }
  block_close(out);
  out << '\n';
}

/**
 * The call of the function that implements tfunction, with the arguments read
 * from the message.
 */
string t_swift_generator::handler_call(t_function* tfunction) {
  string call
      = "handler."
        + (gen_cocoa_ ? function_name(tfunction) : maybe_escape_identifier(tfunction->get_name()))
        + "(";
  const vector<t_field*>& fields = tfunction->get_arglist()->get_members();
  for (vector<t_field*>::const_iterator f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
    if (f_iter != fields.begin()) {
      call += ", ";
    }
    if (!gen_cocoa_ || f_iter != fields.begin()) {
      call += argument_label(*f_iter) + ": ";
    }
    call += "args." + property_name(*f_iter);
  }
  return call + ")";
}

/**
 * What the processor does when the handler throws an error that the IDL does not
 * declare: it prints the error, as TSocketServer does, and answers with a neutral
 * message, unless the client reads no reply. As in Java, a TApplicationError is
 * the answer itself, and a TTransportError ends the connection.
 */
void t_swift_generator::generate_undeclared_error_clause(ostream& out, t_function* tfunction) {
  string message = "Internal error processing " + tfunction->get_name();
  indent(out) << "catch let error where !(error is TTransportError"
              << (tfunction->is_oneway() ? "" : " || error is TApplicationError") << ")";
  block_open(out);
  indent(out) << library_name("print") << "(\"" << message << ": \\(error)\")" << '\n';
  if (!tfunction->is_oneway()) {
    indent(out) << "throw TApplicationError(error: .internalError, message: \"" << message << "\")"
                << '\n';
  }
  block_close(out);
}

/**
 * Generates a service server implementation.
 *
 * Implemented by generating a block for each service function that
 * handles the processing of that function. The blocks are stored in
 * a map and looked up via function/message name.
 *
 * @param tservice The service to generate an implementation for
 */
void t_swift_generator::generate_swift_service_server_implementation(ostream& out,
                                                                     t_service* tservice) {

  string name = tservice->get_name() + "Processor";

  indent(out) << "extension " << name << " : TProcessor";
  block_open(out);
  out << '\n';
  indent(out) << handlers_visibility() << "static let processorHandlers" << (gen_cocoa_ ? " " : "")
              << ": ProcessorHandlerDictionary =";
  block_open(out);

  out << '\n';
  out << indent() << "var processorHandlers = ProcessorHandlerDictionary()" << '\n' << '\n';

  t_service* parent = tservice->get_extends();
  if (parent != nullptr && !gen_cocoa_) {
    // The functions of the extended services
    indent(out) << "for (name, handler) in " << qualified_name(parent, parent->get_name())
                << "Processor.processorHandlers";
    block_open(out);
    indent(out) << "processorHandlers[name] = { try handler($0, $1, $2, $3) }" << '\n';
    block_close(out);
    out << '\n';
  }

  // generate method map for routing incoming calls
  vector<t_function*> functions = tservice->get_functions();
  vector<t_function*>::const_iterator f_iter;
  for (f_iter = functions.begin(); f_iter != functions.end(); ++f_iter) {

    t_function* tfunction = *f_iter;

    string args_type = function_args_helper_struct_type(tservice, *f_iter);

    out << indent() << "processorHandlers[\"" << tfunction->get_name() << "\"] = { sequenceID, inProtocol, outProtocol, handler in" << '\n'
        << '\n';

    indent_up();
    if (!gen_cocoa_) {
      out << indent() << "let args = try " << args_type << ".read(from: inProtocol)" << '\n'
          << '\n'
          << indent() << "try inProtocol.readMessageEnd()" << '\n'
          << '\n';
    } else {
      out << indent() << "let args = try " << args_type << ".readValueFromProtocol(inProtocol)" << '\n'
          << '\n'
          << indent() << "try inProtocol.readMessageEnd()" << '\n'
          << '\n';
    }

    if (tfunction->is_oneway() && !gen_cocoa_) {
      indent(out) << "do";
      block_open(out);
      indent(out) << "try " << handler_call(tfunction) << '\n';
      block_close(out);
      generate_undeclared_error_clause(out, tfunction);
    }

    if (!tfunction->is_oneway() ) {
      string result_type = function_result_helper_struct_type(tservice, tfunction);
      indent(out) << "var result = " << result_type << "()" << '\n';

      indent(out) << "do";
      block_open(out);

      indent(out);
      if (!tfunction->get_returntype()->is_void()) {
        out << "result.success = ";
      }
      out << "try " << handler_call(tfunction) << '\n';
      block_close(out);

      t_struct* xs = tfunction->get_xceptions();
      const vector<t_field*>& xfields = xs->get_members();
      vector<t_field*>::const_iterator x_iter;

      if (!gen_cocoa_) {
        for (x_iter = xfields.begin(); x_iter != xfields.end(); ++x_iter) {
          indent(out) << "catch let error as " << type_name((*x_iter)->get_type()) << " { result."
                      << property_name(*x_iter) << " = error }" << '\n';
        }

        generate_undeclared_error_clause(out, tfunction);
        out << '\n';

        if (!tfunction->is_oneway()) {
          out << indent() << "try outProtocol.writeMessageBegin(name: \"" << tfunction->get_name() << "\", type: .reply, sequenceID: sequenceID)" << '\n'
              << indent() << "try result.write(to: outProtocol)" << '\n'
              << indent() << "try outProtocol.writeMessageEnd()" << '\n'
              << indent() << "try outProtocol.transport.flush()" << '\n';
        }
      } else {
        for (x_iter = xfields.begin(); x_iter != xfields.end(); ++x_iter) {
          indent(out) << "catch let error as " << (*x_iter)->get_type()->get_name();
          block_open(out);
          indent(out) << "result." << (*x_iter)->get_name() << " = error" << '\n';
          block_close(out);
        }

        indent(out) << "catch let error";
        block_open(out);
        out << indent() << "throw error" << '\n';
        block_close(out);

        out << '\n';

        if (!tfunction->is_oneway()) {
          out << indent() << "try outProtocol.writeMessageBeginWithName(\"" << tfunction->get_name() << "\", type: .REPLY, sequenceID: sequenceID)" << '\n'
              << indent() << "try " << result_type << ".writeValue(result, toProtocol: outProtocol)" << '\n'
              << indent() << "try outProtocol.writeMessageEnd()" << '\n';
        }
      }
    }
    block_close(out);

  }

  indent(out) << "return processorHandlers" << '\n';

  block_close(out,false);
  out << "()" << '\n';
  out << '\n';

  if (!gen_cocoa_) {
    indent(out) << "public func process(on inProtocol: TProtocol, outProtocol: TProtocol) throws";
  } else {
    indent(out) << "public func processOnInputProtocol(inProtocol: TProtocol, outputProtocol outProtocol: TProtocol) throws";
  }
  block_open(out);

  out << '\n';
  out << indent() << "let (messageName, " << (gen_cocoa_ ? "_" : "messageType")
      << ", sequenceID) = try inProtocol.readMessageBegin()" << '\n'
      << '\n'
      << indent() << "if let processorHandler = " << name << ".processorHandlers[messageName]";
  block_open(out);
  out << indent() << "do";
  block_open(out);
  out << indent() << "try processorHandler(sequenceID, inProtocol, outProtocol, service)" << '\n';
  block_close(out);
  if (!gen_cocoa_) {
    out << indent() << "catch let error as TApplicationError";
    block_open(out);
    out << indent() << "try outProtocol.writeException(messageName: messageName, sequenceID: sequenceID, ex: error)" << '\n'
        << indent() << "try outProtocol.transport.flush()" << '\n';
    block_close(out);
    block_close(out);
    out << indent() << "else";
    block_open(out);
    out << indent() << "try inProtocol.skip(type: .struct)" << '\n'
        << indent() << "try inProtocol.readMessageEnd()" << '\n'
        << indent() << "if messageType != .oneway";
    block_open(out);
    out << indent() << "let ex = TApplicationError(error: .unknownMethod(methodName: messageName))"
        << '\n'
        << indent()
        << "try outProtocol.writeException(messageName: messageName, sequenceID: sequenceID, ex: "
           "ex)"
        << '\n'
        << indent() << "try outProtocol.transport.flush()" << '\n';
    block_close(out);
  } else {
    out << indent() << "catch let error as NSError";
    block_open(out);
    out << indent() << "try outProtocol.writeExceptionForMessageName(messageName, sequenceID: sequenceID, ex: error)" << '\n';
    block_close(out);
    block_close(out);
    out << indent() << "else";
    block_open(out);
    out << indent() << "try inProtocol.skipType(.STRUCT)" << '\n'
        << indent() << "try inProtocol.readMessageEnd()" << '\n'
        << indent() << "try outProtocol.writeExceptionForMessageName(messageName," << '\n';
    indent_up();
    out << indent() << "sequenceID: sequenceID," << '\n'
        << indent() << "ex: NSError(" << '\n';
    indent_up();
    out << indent() << "domain: TApplicationErrorDomain, " << '\n'
        << indent() << "code: Int(TApplicationError.UnknownMethod.rawValue), " << '\n'
        << indent() << "userInfo: [TApplicationErrorMethodKey: messageName]))" << '\n';
    indent_down();
    indent_down();
  }

  block_close(out);
  block_close(out);
  block_close(out);
  out << '\n';
}

/**
 * The name of a declaration generated for ttype, with its module if that is
 * another one and Swift can find it.
 */
string t_swift_generator::qualified_name(const t_type* ttype, const string& name) {
  const t_program* program = ttype->get_program();
  if (!in_same_module(program) && !type_hides_module(module_name(program))) {
    return module_name(program) + "." + name;
  }
  return name;
}

/**
 * Returns an Swift name
 *
 * @param ttype The type
 * @param class_ref Do we want a Class reference instead of a type reference?
 * @return Swift type name, i.e. Dictionary<Key,Value>
 */
string t_swift_generator::type_name(t_type* ttype, bool is_optional, bool is_forced) {
  string result = "";

  if (ttype->is_base_type()) {
    result += base_type_name((t_base_type*)ttype);
  } else if (ttype->is_map()) {
    t_map *map = (t_map *)ttype;
    result += "TMap<" + type_name(map->get_key_type()) + ", " + type_name(map->get_val_type()) + ">";
  } else if (ttype->is_set()) {
    t_set *set = (t_set *)ttype;
    result += "TSet<" + type_name(set->get_elem_type()) + ">";
  } else if (ttype->is_list()) {
    t_list *list = (t_list *)ttype;
    result += "TList<" + type_name(list->get_elem_type()) + ">";
  }
  else {
    result += qualified_name(ttype, maybe_escape_identifier(ttype->get_name()));
  }

  if (is_optional) {
    result += "?";
  }
  if (is_forced) {
    result += "!";
  }

  return result;
}

/**
 * Returns the Swift type that corresponds to the thrift type.
 *
 * @param tbase The base type
 */
string t_swift_generator::base_type_name(t_base_type* type) {
  t_base_type::t_base tbase = type->get_base();

  switch (tbase) {
  case t_base_type::TYPE_VOID:
    return library_name("Void");
  case t_base_type::TYPE_STRING:
    if (type->is_binary()) {
      return gen_cocoa_ ? "TBinary" : library_name("Data");
    } else {
      return library_name("String");
    }
  case t_base_type::TYPE_BOOL:
    return library_name("Bool");
  case t_base_type::TYPE_I8:
    return library_name("Int8");
  case t_base_type::TYPE_I16:
    return library_name("Int16");
  case t_base_type::TYPE_I32:
    return library_name("Int32");
  case t_base_type::TYPE_I64:
    return library_name("Int64");
  case t_base_type::TYPE_DOUBLE:
    return library_name("Double");
   case t_base_type::TYPE_UUID:
     return library_name("UUID");
  default:
    throw "compiler error: no Swift name for base type " + t_base_type::t_base_name(tbase);
  }
}

/**
 * The lowest bits of an integer constant, as many as its type has. Swift does not
 * compile a number that is out of range, but C++ does, and keeps these bits.
 */
int64_t t_swift_generator::integer_that_fits(t_base_type::t_base type, int64_t value) {
  switch (type) {
  case t_base_type::TYPE_I8:
    return static_cast<int8_t>(value);
  case t_base_type::TYPE_I16:
    return static_cast<int16_t>(value);
  case t_base_type::TYPE_I32:
    return static_cast<int32_t>(value);
  default:
    return value;
  }
}

/**
 * A Swift literal for a double. It has as many digits as exactly the same value
 * needs, and a decimal point, as -0 is an integer without a sign.
 */
string t_swift_generator::double_literal(double value) {
  ostringstream literal;
  int digits = std::numeric_limits<double>::digits10;
  do {
    literal.str("");
    literal << std::setprecision(digits) << value;
  } while (strtod(literal.str().c_str(), nullptr) != value
           && ++digits <= std::numeric_limits<double>::max_digits10);
  if (literal.str().find_first_not_of("-0123456789") == string::npos) {
    literal << ".0";
  }
  return literal.str();
}

/**
 * The bytes of a binary constant: readable for printable ASCII characters, an
 * array for anything else, which need not be valid UTF-8.
 */
string t_swift_generator::binary_literal(const string& value) {
  bool printable = true;
  for (string::const_iterator it = value.begin(); it != value.end(); ++it) {
    printable = printable && *it >= 0x20 && *it < 0x7f;
  }
  if (printable) {
    return "\"" + escape_string(value) + "\".utf8";
  }
  ostringstream bytes;
  bytes << "[" << std::hex << std::setfill('0');
  for (string::const_iterator it = value.begin(); it != value.end(); ++it) {
    bytes << (it == value.begin() ? "" : ", ") << "0x" << std::setw(2)
          << static_cast<int>(static_cast<unsigned char>(*it));
  }
  bytes << "]";
  return bytes.str();
}

/**
 * Renders full constant value (as would be seen after an '=')
 *
 * @param scope The struct whose declaration or extension holds the value, if any
 */
void t_swift_generator::render_const_value(ostream& out,
                                           t_type* type,
                                           t_const_value* value,
                                           t_struct* scope) {
  type = get_true_type(type);
  string name = value_type_name(type, scope);
  string init = name.empty() ? ".init(" : name + "(";

  if (type->is_base_type()) {
    t_base_type::t_base tbase = ((t_base_type*)type)->get_base();
    switch (tbase) {
    case t_base_type::TYPE_STRING:
      if (type->is_binary()) {
        out << init << binary_literal(value->get_string()) << ")";
      } else {
        out << "\"" << get_escaped_string(value) << "\"";
      }
      break;
    case t_base_type::TYPE_BOOL:
      out << ((value->get_integer() > 0) ? "true" : "false");
      break;
    case t_base_type::TYPE_I8:
    case t_base_type::TYPE_I16:
    case t_base_type::TYPE_I32:
    case t_base_type::TYPE_I64:
      out << init << integer_that_fits(tbase, value->get_integer()) << ")";
      break;
    case t_base_type::TYPE_DOUBLE:
      out << init;
      if (value->get_type() == t_const_value::CV_INTEGER) {
        out << value->get_integer();
      } else {
        out << double_literal(value->get_double());
      }
      out << ")";
      break;
    case t_base_type::TYPE_UUID:
      out << init << "uuidString: \"" << get_escaped_string(value) << "\")!";
      break;
    default:
      throw "compiler error: no const of base type " + t_base_type::t_base_name(tbase);
    }
  } else if (type->is_enum()) {
    if (gen_cocoa_) { // Swift2/Cocoa compatibility
      out << value->get_identifier();
    } else {
      t_enum_value* enum_value
          = ((t_enum*)type)->get_constant_by_name(value->get_identifier_name());
      out << name << "." << enum_case_name((t_enum*)type, enum_value);
    }
  } else if (type->is_struct() || type->is_xception()) {

    const vector<t_field*>& fields = ((t_struct*)type)->get_members();
    vector<t_field*>::const_iterator f_iter;

    const map<t_const_value*, t_const_value*, t_const_value::value_compare>& val = value->get_map();
    map<t_const_value*, t_const_value*, t_const_value::value_compare>::const_iterator v_iter;

    if (((t_struct*)type)->is_union()) {
      if (val.size() != 1) {
        throw "constant error: a value of union " + type->get_name() + " needs exactly one field";
      }
      t_field* member = ((t_struct*)type)->get_field_by_name(val.begin()->first->get_string());
      out << (needs_implicit_type(member) ? "" : name) << "."
          << maybe_escape_identifier(member->get_name()) << "(val: ";
      render_const_value(out, member->get_type(), val.begin()->second, scope);
      out << ")";
      return;
    }

    // The generated initializers take either the non-optional fields only, or
    // every field. Use the latter as soon as one optional field has a value.
    bool use_all_fields_init = false;
    for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
      if (!field_is_optional(*f_iter)) {
        continue;
      }
      for (v_iter = val.begin(); v_iter != val.end(); ++v_iter) {
        if ((*f_iter)->get_name() == v_iter->first->get_string()) {
          use_all_fields_init = true;
        }
      }
    }

    out << init;
    bool first = true;
    for (f_iter = fields.begin(); f_iter != fields.end(); ++f_iter) {
      t_field* tfield = *f_iter;
      bool optional = field_is_optional(tfield);
      if (optional && !use_all_fields_init) {
        continue;
      }

      t_const_value* field_value = nullptr;
      for (v_iter = val.begin(); v_iter != val.end(); ++v_iter) {
        if (tfield->get_name() == v_iter->first->get_string()) {
          field_value = v_iter->second;
        }
      }

      string idl_default = idl_default_value(tfield, scope);
      if (field_value == nullptr && !use_all_fields_init && !idl_default.empty()) {
        continue; // a default argument of the initializer
      }

      if (!first) {
        out << ", ";
      }
      first = false;
      out << argument_label(tfield) << ": ";

      if (field_value) {
        out << render_field_value(tfield, field_value, scope);
      } else if (!idl_default.empty()) {
        out << idl_default;
      } else if (optional) {
        out << "nil";
      } else if (tfield->get_req() == t_field::T_REQUIRED) {
        throw "constant error: required field " + type->get_name() + "." + tfield->get_name()
            + " has no value";
      } else {
        // A field with default requiredness that the constant leaves out holds
        // the default value of its type, as in the other languages.
        render_default_value(out, tfield->get_type());
      }
    }
    out << ")";

  } else if (type->is_map()) {

    t_type* ktype = ((t_map*)type)->get_key_type();
    t_type* vtype = ((t_map*)type)->get_val_type();

    const map<t_const_value*, t_const_value*, t_const_value::value_compare>& val = value->get_map();
    map<t_const_value*, t_const_value*, t_const_value::value_compare>::const_iterator v_iter;

    if (val.empty()) {
      // [] would be an empty array literal
      out << "[:]";
      return;
    }

    out << "[";

    for (v_iter = val.begin(); v_iter != val.end();) {

      render_const_value(out, ktype, v_iter->first, scope);
      out << ": ";
      render_const_value(out, vtype, v_iter->second, scope);

      if (++v_iter != val.end()) {
        out << ", ";
      }
    }

    out << "]";

  } else if (type->is_list() || type->is_set()) {

    t_type* etype
        = type->is_list() ? ((t_list*)type)->get_elem_type() : ((t_set*)type)->get_elem_type();

    out << "[";

    const vector<t_const_value*>& val = value->get_list();
    for (vector<t_const_value*>::const_iterator v_iter = val.begin(); v_iter != val.end();) {
      render_const_value(out, etype, *v_iter, scope);
      if (++v_iter != val.end()) {
        out << ", ";
      }
    }

    out << "]";

  } else {
    throw "compiler error: no const of type " + type->get_name();
  }
}

/**
 * Collects the names of the types that Swift has for a program and the ones it
 * includes.
 */
void t_swift_generator::find_declared_types(t_program* program, std::set<t_program*>& visited) {
  if (!visited.insert(program).second) {
    return;
  }
  std::set<string> names;
  for (t_enum* tenum : program->get_enums()) {
    names.insert(tenum->get_name());
  }
  for (t_typedef* ttypedef : program->get_typedefs()) {
    names.insert(ttypedef->get_symbolic());
  }
  for (t_struct* tstruct : program->get_objects()) {
    names.insert(tstruct->get_name());
  }
  for (t_service* tservice : program->get_services()) {
    names.insert(tservice->get_name());
  }
  declared_types_.insert(names.begin(), names.end());
  if (in_same_module(program)) {
    module_types_.insert(names.begin(), names.end());
  }
  for (t_program* include : program->get_includes()) {
    find_declared_types(include, visited);
  }
}

/**
 * Finds the fields with default requiredness through which a struct contains
 * itself, in a program and the ones it includes. If such a field were not
 * optional in Swift, a value of the struct would need another one without end:
 * nobody could construct it, and reading would fail at the innermost one.
 */
void t_swift_generator::find_recursive_fields(t_program* program,
                                              std::set<t_program*>& visited,
                                              std::set<t_field*>& found) {
  if (!visited.insert(program).second) {
    return;
  }
  for (t_program* include : program->get_includes()) {
    find_recursive_fields(include, visited, found);
  }
  for (t_struct* tstruct : program->get_objects()) {
    if (tstruct->is_union()) {
      continue;
    }
    for (t_field* tfield : tstruct->get_members()) {
      std::set<t_struct*> seen;
      if (tfield->get_req() != t_field::T_REQUIRED && !field_is_optional(tfield)
          && struct_requires(tfield->get_type(), tstruct, seen)) {
        found.insert(tfield);
      }
    }
  }
}

/**
 * Whether every value of a type contains a value of the target struct. That goes
 * through the fields of structs that are not optional. Containers can be empty,
 * and a union can hold another member.
 */
bool t_swift_generator::struct_requires(t_type* ttype,
                                        t_struct* target,
                                        std::set<t_struct*>& visited) {
  t_type* type = get_true_type(ttype);
  if (!type->is_struct() && !type->is_xception()) {
    return false;
  }
  t_struct* tstruct = (t_struct*)type;
  if (tstruct->is_union()) {
    return false;
  }
  if (tstruct == target) {
    return true;
  }
  if (!visited.insert(tstruct).second) {
    return false;
  }
  for (t_field* tfield : tstruct->get_members()) {
    if (!field_is_optional(tfield) && struct_requires(tfield->get_type(), target, visited)) {
      return true;
    }
  }
  return false;
}

/**
 * Whether a union contains itself, directly or through other unions. Structs
 * and exceptions are generated as classes and containers store their elements
 * out of line, so only paths made of unions can make a union infinitely large.
 */
bool t_swift_generator::union_is_recursive(t_struct* tunion) {
  std::set<t_struct*> visited;
  const vector<t_field*>& members = tunion->get_members();
  for (vector<t_field*>::const_iterator m_iter = members.begin(); m_iter != members.end();
       ++m_iter) {
    if (union_reaches((*m_iter)->get_type(), tunion, visited)) {
      return true;
    }
  }
  return false;
}

bool t_swift_generator::union_reaches(t_type* ttype,
                                      t_struct* target,
                                      std::set<t_struct*>& visited) {
  t_type* type = get_true_type(ttype);
  if (!type->is_struct()) {
    return false;
  }
  t_struct* tstruct = (t_struct*)type;
  if (!tstruct->is_union()) {
    return false;
  }
  if (tstruct == target) {
    return true;
  }
  if (!visited.insert(tstruct).second) {
    return false;
  }
  const vector<t_field*>& members = tstruct->get_members();
  for (vector<t_field*>::const_iterator m_iter = members.begin(); m_iter != members.end();
       ++m_iter) {
    if (union_reaches((*m_iter)->get_type(), target, visited)) {
      return true;
    }
  }
  return false;
}

/**
 * Whether a struct has a default value: not if it needs one of a union, or one
 * of itself.
 */
bool t_swift_generator::has_default_value(t_struct* tstruct) {
  if (tstruct->is_union()) {
    return false;
  }
  if (default_values_.count(tstruct) != 0) {
    return default_values_[tstruct];
  }
  default_values_[tstruct] = false; // for the fields, while this is not known
  for (t_field* tfield : tstruct->get_members()) {
    t_type* type = get_true_type(tfield->get_type());
    if ((type->is_struct() || type->is_xception()) && !field_is_optional(tfield)
        && idl_default_value(tfield, nullptr).empty() && !has_default_value((t_struct*)type)) {
      return false;
    }
  }
  return default_values_[tstruct] = true;
}

/**
 * Renders the default value of a type: what a field with default requiredness
 * holds when a constant leaves it out.
 */
void t_swift_generator::render_default_value(ostream& out, t_type* ttype) {
  // Uses always have a contextual type (an initializer argument, or the right
  // side of ?? in a reader), so the value names no type: inside a struct's
  // extension a member may shadow a type of the same name.
  t_type* type = get_true_type(ttype);

  if (type->is_base_type()) {
    t_base_type::t_base tbase = ((t_base_type*)type)->get_base();
    switch (tbase) {
    case t_base_type::TYPE_STRING:
      out << (type->is_binary() ? ".init()" : "\"\"");
      break;
    case t_base_type::TYPE_BOOL:
      out << "false";
      break;
    case t_base_type::TYPE_I8:
    case t_base_type::TYPE_I16:
    case t_base_type::TYPE_I32:
    case t_base_type::TYPE_I64:
      out << "0";
      break;
    case t_base_type::TYPE_DOUBLE:
      out << "0.0";
      break;
    case t_base_type::TYPE_UUID:
      out << ".init(uuidString: \"00000000-0000-0000-0000-000000000000\")!";
      break;
    default:
      throw "compiler error: no default value for base type " + t_base_type::t_base_name(tbase);
    }
  } else if (type->is_enum()) {
    // Zero, as in C++ and Go, or the first value if there is none for zero
    t_enum* tenum = (t_enum*)type;
    t_enum_value* zero = tenum->get_constant_by_value(0);
    if (zero != nullptr) {
      out << "." << enum_case_name(tenum, zero);
    } else {
      out << ".init()";
    }
  } else if (type->is_map()) {
    out << "[:]";
  } else if (type->is_list() || type->is_set()) {
    out << "[]";
  } else if (type->is_struct() || type->is_xception()) {
    t_struct* tstruct = (t_struct*)type;
    if (tstruct->is_union()) {
      throw "constant error: union " + tstruct->get_name()
          + " has no default value; give the field a value";
    }
    if (!has_default_value(tstruct)) {
      throw "constant error: " + tstruct->get_name()
          + " has no default value; give the field a value";
    }
    out << ".thriftDefault";
  } else {
    throw "compiler error: no default value for type " + type->get_name();
  }
}

/**
 * Declares an Swift property.
 *
 * @param tfield The field to declare a property for
 * @param tstruct The struct that has the field
 */
string t_swift_generator::declare_property(t_field* tfield, bool is_private, t_struct* tstruct) {

  string visibility = is_private ? (gen_cocoa_ ? "private" : "fileprivate") : "public";

  ostringstream render;

  render << visibility << " var " << property_name(tfield);

  if (field_is_optional(tfield)) {
    render << (gen_cocoa_ ? " " : "") << ": " << type_name(tfield->get_type(), true);
    if (!gen_cocoa_) {
      string default_value = idl_default_value(tfield, tstruct);
      render << (default_value.empty() ? "" : " = ") << default_value;
    }
  }
  else {
    if (!gen_cocoa_) {
      render << ": " << type_name(tfield->get_type(), false);
    } else {
      // Swift2/Cocoa backward compat, Bad, default init
      render << " = " << type_name(tfield->get_type(), false) << "()";
    }
  }

  return render.str();
}

/**
 * Renders a function signature
 *
 * @param tfunction Function definition
 * @return String of rendered function definition
 */
string t_swift_generator::function_signature(t_function* tfunction) {

  string result
      = "func "
        + (gen_cocoa_ ? function_name(tfunction) : maybe_escape_identifier(tfunction->get_name()));

  result += "(" + argument_list(tfunction->get_arglist(), "", false) + ") throws"; /// argsreview

  t_type* ttype = tfunction->get_returntype();
  if (!ttype->is_void()) {
    result += " -> " + type_name(ttype);
  }

  return result;
}

/**
 * Renders the part of a function docstring that describes the parameters. The
 * comment for one of them can have several lines.
 */
void t_swift_generator::generate_parameters_docstring(ostream& out, t_struct* arglist) {
  if (!arglist->get_members().empty()) {
    indent(out) << "/// - Parameters:" << '\n';
  }
  for (t_field* tfield : arglist->get_members()) {
    indent(out) << "///   - " << tfield->get_name() << ": ";
    string prefix;
    stringstream doc(tfield->get_doc());
    for (string line; std::getline(doc, line);) {
      if (!line.empty()) {
        out << prefix << line;
        prefix = "\n" + indent() + "///     ";
      }
    }
    out << '\n';
  }
}

/**
 * Renders a function docstring
 *
 * @param tfunction Function definition
 * @return String of rendered function definition
 */
void t_swift_generator::function_docstring(ostream& out, t_function* tfunction) {

    // Generate docstring with following format:
    // /// <Description>
    // /// <empty line>
    // /// - Parameters:
    // ///   - <parameter>: <parameter docstring>
    // /// - Returns: <return type> (Thrift has no docstring on return val)
    // /// - Throws: <exception types>

    // Description
    string doc = tfunction->get_doc();
    generate_docstring(out, doc);
    indent(out) << "///" << '\n';

    // Parameters
    generate_parameters_docstring(out, tfunction->get_arglist());

    // Returns
    t_type* ttype = tfunction->get_returntype();
    if (!ttype->is_void()) {
      indent(out) << "/// - Returns: " << type_name(ttype) << '\n';
    }

    // Throws
    indent(out) << "/// - Throws: ";
    t_struct* xs = tfunction->get_xceptions();
    const vector<t_field*>& xceptions = xs->get_members();
    vector<t_field*>::const_iterator x_iter;
    for (x_iter = xceptions.begin(); x_iter != xceptions.end(); ++x_iter) {
      out << type_name((*x_iter)->get_type());
      if (*x_iter != xceptions.back()) {
        out << ", ";
      }    }
    out << '\n';
}

/**
 * Renders a function docstring
 *
 * @param tfunction Function definition
 * @return String of rendered function definition
 */
void t_swift_generator::async_function_docstring(ostream& out, t_function* tfunction) {
    // Generate docstring with following format:
    // /// <Description>
    // /// <empty line>
    // /// - Parameters:
    // ///   - <parameter>: <parameter docstring>
    // ///   - callback: <callback types>

    // Description
    string doc = tfunction->get_doc();
    generate_docstring(out, doc);
    indent(out) << "///" << '\n';

    // Parameters
    generate_parameters_docstring(out, tfunction->get_arglist());

    // completion
    indent(out) << "///   - completion: Result<" << type_name(tfunction->get_returntype())
                << ", Error> wrapping return and following Exceptions: ";
    t_struct* xs = tfunction->get_xceptions();
    const vector<t_field*>& xceptions = xs->get_members();
    vector<t_field*>::const_iterator x_iter;
    for (x_iter = xceptions.begin(); x_iter != xceptions.end(); ++x_iter) {
      out << type_name((*x_iter)->get_type());
      if (*x_iter != xceptions.back()) {
        out << ", ";
      }
    }
    out << '\n';
}

/**
 * Renders a function signature that returns asynchronously via blocks.
 *
 * @param tfunction Function definition
 * @return String of rendered function definition
 */
string t_swift_generator::async_function_signature(t_function* tfunction) {
  t_type* ttype = tfunction->get_returntype();
  t_struct* targlist = tfunction->get_arglist();
  string result
      = "func "
        + (gen_cocoa_ ? function_name(tfunction) : maybe_escape_identifier(tfunction->get_name()));

  if (!gen_cocoa_) {
    string response_string = "(" + library_name("Result") + "<" + type_name(ttype) + ", "
                             + library_name("Error") + ">) -> " + library_name("Void");
    result += "(" + argument_list(tfunction->get_arglist(), "", false)
            + (targlist->get_members().size() ? ", " : "")
            + "completion: @escaping " + response_string + ")";
  } else {
    string response_param = "(" + ((ttype->is_void()) ? "" : type_name(ttype)) + ") -> Void";
    result += "(" + argument_list(tfunction->get_arglist(), "", false)
            + (targlist->get_members().size() ? ", " : "")
            + "success: " + response_param + ", "
            + "failure: (NSError) -> Void) throws";
  }
  return result;
}

/**
 * Renders a function signature that returns asynchronously via promises.
 * ONLY FOR Swift2/Cocoa BACKWARDS COMPATIBILITY
 *
 * @param tfunction Function definition
 * @return String of rendered function definition
 */
string t_swift_generator::promise_function_signature(t_function* tfunction) {
  return "func " + function_name(tfunction) + "(" + argument_list(tfunction->get_arglist(), "", false) + ") throws "
         + "-> Promise<" + type_name(tfunction->get_returntype()) + ">";
}

/**
 * Renders a verbose function name suitable for a Swift method.  ONLY FOR Swift2/Cocoa BACKWARDS COMPATIBILITY
 */
string t_swift_generator::function_name(t_function* tfunction) {
  string name = tfunction->get_name();
  if (!tfunction->get_arglist()->get_members().empty()) {
    string first_arg = tfunction->get_arglist()->get_members().front()->get_name();
    if (name.size() < first_arg.size() ||
        lowercase(name.substr(name.size()-first_arg.size())) != lowercase(first_arg)) {
      name += "With" + capitalize(tfunction->get_arglist()->get_members()[0]->get_name());
    }
  }
  return name;
}

/**
 * Renders a Swift method argument list
 */
string t_swift_generator::argument_list(t_struct* tstruct, string protocol_name, bool is_internal) {
  string result = "";
  bool include_protocol = !protocol_name.empty();

  const vector<t_field*>& fields = tstruct->get_members();
  vector<t_field*>::const_iterator f_iter;

  if (include_protocol) {
    result += protocol_name + ": TProtocol";
    if (!fields.empty()) {
      result += ", ";
    }
  } else if (!fields.empty() && is_internal && gen_cocoa_) {
    // Force first argument to be named, Swift2/Cocoa backwards compat
    result += fields.front()->get_name() + " ";
  }

  for (f_iter = fields.begin(); f_iter != fields.end();) {
    t_field* arg = *f_iter;

    if (!gen_cocoa_) {
      // optional args not usually permitted for some reason, even though dynamic langs handle it
      // use annotation "swift.nullable" to achieve
      result += parameter(arg, tstruct, true) + ": "
                + type_name(arg->get_type(), field_is_optional(arg));
    } else {
      result += arg->get_name() + ": " + type_name(arg->get_type());
    }

    if (++f_iter != fields.end()) {
      result += ", ";
    }
  }
  return result;
}

/**
 * https://developer.apple.com/library/ios/documentation/Swift/Conceptual/Swift_Programming_Language/LexicalStructure.html
 *
 */

void t_swift_generator::populate_reserved_words() {
  if (!gen_cocoa_) {
    swift_reserved_words_.insert("__COLUMN__");
    swift_reserved_words_.insert("__FILE__");
    swift_reserved_words_.insert("__FUNCTION__");
    swift_reserved_words_.insert("__LINE__");
    swift_reserved_words_.insert("Any");
    swift_reserved_words_.insert("any");
    swift_reserved_words_.insert("as");
    swift_reserved_words_.insert("associatedtype");
    swift_reserved_words_.insert("associativity");
    swift_reserved_words_.insert("await");
    swift_reserved_words_.insert("break");
    swift_reserved_words_.insert("case");
    swift_reserved_words_.insert("catch");
    swift_reserved_words_.insert("class");
    swift_reserved_words_.insert("continue");
    swift_reserved_words_.insert("convenience");
    swift_reserved_words_.insert("default");
    swift_reserved_words_.insert("defer");
    swift_reserved_words_.insert("deinit");
    swift_reserved_words_.insert("didSet");
    swift_reserved_words_.insert("do");
    swift_reserved_words_.insert("dynamic");
    swift_reserved_words_.insert("dynamicType");
    swift_reserved_words_.insert("each");
    swift_reserved_words_.insert("else");
    swift_reserved_words_.insert("enum");
    swift_reserved_words_.insert("extension");
    swift_reserved_words_.insert("fallthrough");
    swift_reserved_words_.insert("false");
    swift_reserved_words_.insert("fileprivate");
    swift_reserved_words_.insert("final");
    swift_reserved_words_.insert("for");
    swift_reserved_words_.insert("func");
    swift_reserved_words_.insert("get");
    swift_reserved_words_.insert("guard");
    swift_reserved_words_.insert("if");
    swift_reserved_words_.insert("import");
    swift_reserved_words_.insert("in");
    swift_reserved_words_.insert("indirect");
    swift_reserved_words_.insert("infix");
    swift_reserved_words_.insert("init");
    swift_reserved_words_.insert("inout");
    swift_reserved_words_.insert("internal");
    swift_reserved_words_.insert("is");
    swift_reserved_words_.insert("lazy");
    swift_reserved_words_.insert("left");
    swift_reserved_words_.insert("let");
    swift_reserved_words_.insert("mutating");
    swift_reserved_words_.insert("nil");
    swift_reserved_words_.insert("none");
    swift_reserved_words_.insert("nonisolated");
    swift_reserved_words_.insert("nonmutating");
    swift_reserved_words_.insert("open");
    swift_reserved_words_.insert("operator");
    swift_reserved_words_.insert("optional");
    swift_reserved_words_.insert("override");
    swift_reserved_words_.insert("postfix");
    swift_reserved_words_.insert("precedence");
    swift_reserved_words_.insert("precedencegroup");
    swift_reserved_words_.insert("prefix");
    swift_reserved_words_.insert("private");
    swift_reserved_words_.insert("protocol");
    swift_reserved_words_.insert("Protocol");
    swift_reserved_words_.insert("public");
    swift_reserved_words_.insert("repeat");
    swift_reserved_words_.insert("required");
    swift_reserved_words_.insert("rethrows");
    swift_reserved_words_.insert("return");
    swift_reserved_words_.insert("right");
    swift_reserved_words_.insert("self");
    swift_reserved_words_.insert("Self");
    swift_reserved_words_.insert("sending");
    swift_reserved_words_.insert("set");
    swift_reserved_words_.insert("some");
    swift_reserved_words_.insert("static");
    swift_reserved_words_.insert("struct");
    swift_reserved_words_.insert("subscript");
    swift_reserved_words_.insert("super");
    swift_reserved_words_.insert("switch");
    swift_reserved_words_.insert("throw");
    swift_reserved_words_.insert("throws");
    swift_reserved_words_.insert("true");
    swift_reserved_words_.insert("try");
    swift_reserved_words_.insert("Type");
    swift_reserved_words_.insert("typealias");
    swift_reserved_words_.insert("unowned");
    swift_reserved_words_.insert("var");
    swift_reserved_words_.insert("weak");
    swift_reserved_words_.insert("where");
    swift_reserved_words_.insert("while");
    swift_reserved_words_.insert("willSet");
  } else {
    swift_reserved_words_.insert("Self");
    swift_reserved_words_.insert("associatedtype");
    swift_reserved_words_.insert("defer");
    swift_reserved_words_.insert("deinit");
    swift_reserved_words_.insert("dynamicType");
    swift_reserved_words_.insert("enum");
    swift_reserved_words_.insert("extension");
    swift_reserved_words_.insert("fallthrough");
    swift_reserved_words_.insert("false");
    swift_reserved_words_.insert("func");
    swift_reserved_words_.insert("guard");
    swift_reserved_words_.insert("init");
    swift_reserved_words_.insert("inout");
    swift_reserved_words_.insert("internal");
    swift_reserved_words_.insert("let");
    swift_reserved_words_.insert("operator");
    swift_reserved_words_.insert("protocol");
    swift_reserved_words_.insert("repeat");
    swift_reserved_words_.insert("rethrows");
    swift_reserved_words_.insert("struct");
    swift_reserved_words_.insert("subscript");
    swift_reserved_words_.insert("throws");
    swift_reserved_words_.insert("true");
    swift_reserved_words_.insert("typealias");
    swift_reserved_words_.insert("where");
  }
}

/**
 * A reference to the member of a struct for a field.
 *
 * @param object The struct, or "" for the instance itself
 */
string t_swift_generator::member(const string& object, t_field* tfield) {
  string name = property_name(tfield);
  // hash(into:) has a parameter called hasher, and self alone is the whole struct
  if (!object.empty() || name == "hasher" || name == "`self`") {
    name = (object.empty() ? "self" : object) + "." + name;
  }
  return name;
}

/**
 * The label of a field in a call. Only inout needs backticks there, and Swift
 * warns about others.
 */
string t_swift_generator::argument_label(t_field* tfield) {
  return tfield->get_name() == "inout" ? "`inout`" : tfield->get_name();
}

/**
 * The declaration of a parameter for a field, without its type. Its label is the
 * name of the field.
 */
string t_swift_generator::parameter(t_field* tfield, t_struct* tstruct, bool in_client) {
  string label = maybe_escape_identifier(tfield->get_name());
  string name = parameter_value(tfield, tstruct, in_client);
  return name == label ? label : label + " " + name;
}

/**
 * The name of a parameter for a field inside the function: the name of the
 * field, unless the function itself uses that name.
 *
 * @param in_client Whether the function is one of a client, or an initializer
 */
string t_swift_generator::parameter_value(t_field* tfield, t_struct* tstruct, bool in_client) {
  static const std::set<string> client_names
      = {"completion", "factory", "outProtocol", "proto", "Protocol", "sequenceID", "transport"};
  string name = tfield->get_name();
  if (name != "self"
      && !(in_client
           && (client_names.count(name) != 0 || name.compare(0, 5, "send_") == 0
               || name.compare(0, 5, "recv_") == 0))) {
    return maybe_escape_identifier(name);
  }
  do {
    name = "_" + name;
  } while (tstruct->get_field_by_name(name) != nullptr);
  return name;
}

string t_swift_generator::maybe_escape_identifier(const string& identifier) {
  if (swift_reserved_words_.find(identifier) != swift_reserved_words_.end()) {
    return "`" + identifier + "`";
  }
  return identifier;
}

/**
 * Converts the parse type to a Swift TType enumeration.
 */
string t_swift_generator::type_to_enum(t_type* type, bool qualified) {
  type = get_true_type(type);

  string result = qualified ? "TType." : ".";
  if (!gen_cocoa_) {
    if (type->is_base_type()) {
      t_base_type::t_base tbase = ((t_base_type*)type)->get_base();
      switch (tbase) {
        case t_base_type::TYPE_VOID:
          throw "NO T_VOID CONSTRUCT";
        case t_base_type::TYPE_STRING:
          return result + "string";
        case t_base_type::TYPE_BOOL:
          return result + "bool";
        case t_base_type::TYPE_I8:
          return result + "i8";
        case t_base_type::TYPE_I16:
          return result + "i16";
        case t_base_type::TYPE_I32:
          return result + "i32";
        case t_base_type::TYPE_I64:
          return result + "i64";
        case t_base_type::TYPE_DOUBLE:
          return result + "double";
        case t_base_type::TYPE_UUID:
          return result + "uuid";
        default:
          throw "compiler error: unhandled type";
      }
    } else if (type->is_enum()) {
      return result + "i32";
    } else if (type->is_struct() || type->is_xception()) {
      return result + "struct";
    } else if (type->is_map()) {
      return result + "map";
    } else if (type->is_set()) {
      return result + "set";
    } else if (type->is_list()) {
      return result + "list";
    }
  } else {
    if (type->is_base_type()) {
      t_base_type::t_base tbase = ((t_base_type*)type)->get_base();
      switch (tbase) {
        case t_base_type::TYPE_VOID:
          throw "NO T_VOID CONSTRUCT";
        case t_base_type::TYPE_STRING:
          return result + "STRING";
        case t_base_type::TYPE_BOOL:
          return result + "BOOL";
        case t_base_type::TYPE_I8:
          return result + "BYTE";
        case t_base_type::TYPE_I16:
          return result + "I16";
        case t_base_type::TYPE_I32:
          return result + "I32";
        case t_base_type::TYPE_I64:
          return result + "I64";
        case t_base_type::TYPE_DOUBLE:
          return result + "DOUBLE";
        case t_base_type::TYPE_UUID:
          return result + "UUID";
        default:
          throw "compiler error: unhandled type";
      }
    } else if (type->is_enum()) {
      return result + "I32";
    } else if (type->is_struct() || type->is_xception()) {
      return result + "STRUCT";
    } else if (type->is_map()) {
      return result + "MAP";
    } else if (type->is_set()) {
      return result + "SET";
    } else if (type->is_list()) {
      return result + "LIST";
    }
  }

  throw "INVALID TYPE IN type_to_enum: " + type->get_name();
}


std::string t_swift_generator::display_name() const {
  return "Swift 3.0";
}

THRIFT_REGISTER_GENERATOR(
    swift,
    "Swift",
    "    log_unexpected:  Log every time an unexpected field ID or type is encountered.\n"
    "    debug_descriptions:\n"
    "                     Allow use of debugDescription so the app can add description via a "
    "category/extension\n"
    "    async_clients:   Generate clients which invoke asynchronously via block syntax.\n"
    "    namespaced:      Generate source in Module scoped output directories for Swift "
    "Namespacing.\n"
    "    cocoa:           Generate Swift 2.x code compatible with the Thrift/Cocoa library\n"
    "    promise_kit:     Generate clients which invoke asynchronously via promises (only use with "
    "cocoa flag)\n"
    "    safe_enums:      Generate enum types with an unknown case to handle unspecified values "
    "rather than throw a serialization error\n")
